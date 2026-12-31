# Backend

## Overview

The backend is a Haskell service built with Servant, Warp, and hledger-lib. It
reads configured hledger journals into separate immutable in-memory snapshots,
reloads them automatically when their files change, and serves JSON under
`/api/v1`. It never writes to the journals.

```text
backend/src/Hedger/
  Config.hs                  # CLI + YAML configuration
  Domain/
    Account.hs               # account tree, balances, valuation
    Activity.hs              # kind-specific activity reports
    ActivityEvent.hs         # typed movements (asset, liability, income, expense)
    Cashflow.hs              # income/expense period reports
    Error.hs                 # domain error types
    Investment.hs            # investment and asset-class mappings
    InvestmentPerformance.hs # what each scope is worth, cost, earned, and returned
    NetWorth.hs              # balance-sheet stock and return decomposition
    Period.hs                # cadence and period math
    Snapshot.hs              # the immutable snapshot record
    Transaction.hs           # the main label of a transaction
    Valuation.hs             # display-commodity projection, warnings
    Xirr.hs                  # XIRR solver
    Internal/
      Account.hs             # account tree internals
      Cashflow.hs            # cashflow report internals
      Currency.hs            # ISO 4217 codes
      InvestmentPerformance.hs # figures per scope and day, read from the history
      NetWorth.hs
      PeriodReport.hs
      PortfolioHistory.hs    # one pass over the transactions: positions and figures
      Position.hs            # quantity and cost of one commodity in one account
      Transaction.hs
      TransactionEffects.hs  # what a transaction does; source of labels and activity
      Worth.hs               # an amount of money of which parts may be unknown
  Application/
    AppM.hs                  # ReaderT Env (ExceptT AppError IO)
    AccountRegisterQuery.hs  # register query logic
    Accounts.hs              # account tree and register
    Analytics.hs             # net-worth/cashflow/activity facade
    Common.hs                # shared application helpers, metadata
    Events.hs                # state subscription for SSE
    Granularity.hs           # monthly/yearly as a cadence
    Investments.hs           # investment query orchestration
    PageRequest.hs           # shared pagination/date-range parsing
    System.hs                # health, bootstrap, status
    TransactionQuery.hs      # hledger query parsing and pagination
    Transactions.hs          # transaction listing
    Internal/
      Cursor.hs              # cursor encoding/decoding
  Interface/
    HTTP/
      API.hs                 # combined Servant type
      Catalog.hs             # catalog, health, and ledger route dispatch
      Core/
        Common.hs            # shared DTOs, ResponseMetadata, parsing helpers
        Errors.hs            # error envelope
        Middleware.hs        # request context, error normalization
      Endpoints/
        Accounts.hs
        Analytics.hs
        Events.hs            # Server-Sent Events
        Investments.hs
        System.hs
        Transactions.hs
      Static.hs              # frontend files, runtime config, cleanup worker
  Infrastructure/
    JournalIncludes.hs       # include targets, readable without a full parse
    JournalWatcher.hs        # fsnotify-based automatic reload
    SnapshotStore.hs         # journal loading, STM snapshot publication
  Runtime/
    Server.hs                # public re-export
    Internal/Server.hs       # Warp server, signal handlers, middleware
```

## Layering

```text
Interface.HTTP -> Application -> Domain
Runtime -> Application
Infrastructure -> Domain (snapshot boundary only)
```

The Domain layer has no `AppM` dependency and operates on plain `Snapshot`
values. The Application layer threads `AppM` for snapshot access and
configuration. The Interface layer translates HTTP to application calls.
Infrastructure handles I/O.

## The AppM monad stack

```haskell
type AppM = ReaderT Env (ExceptT AppError IO)

data Env = Env
    { config        :: Config
    , snapshotStore :: SnapshotStore
    , ledgerId      :: Text
    , today         :: IO Day
    }
```

`requireSnapshot` reads the store and the clock and returns a `SnapshotContext`
carrying the snapshot, its freshness (`Fresh` or `Stale error`), and `asOfDay` (see
"Reporting date"). `today` is the server's local date (it respects `TZ`); tests
supply their own. Handlers run in `AppM`
via `Interface.HTTP.Core.Common.runAction`, which converts `AppError` into the
JSON error envelope. `runAppM` catches synchronous exceptions and maps them to
`InternalError`, rethrowing asynchronous exceptions.

## Configuration

Configuration is parsed once at startup from the required `--config PATH` YAML
file. It names one or more ledgers and a default selection. Types are parsed
into valid values at the boundary: the port becomes `Port` (1–65535), ledger
IDs are URL-safe, and fiscal-year starts become `MonthOfYear` (1–12).

### YAML format

```yaml
version: 3

server:
  listenAddress: "127.0.0.1"
  port: 8080

defaultLedger: personal

ledgers:
  - id: personal
    label: Personal
    journalPath: "examples/india-us-portfolio-2023-2025.journal"
    configPath: "examples/personal.settings.yaml"
```

`examples/personal.settings.yaml`:

```yaml
version: 1

display:
  commodity: "INR"
  fiscalYearStartMonth: 4

investments:
  gainMappings:
    - assetAccount: "assets:debt:fd"
      gainAccounts: ["income:interest:fd"]
    - assetAccount: "assets:equity"
      gainAccounts: ["income:dividend:india", "income:dividend:us"]
      realisedGainAccounts: ["income:capital-gains"]
      feeAccounts: ["expenses:brokerage"]
  assetClasses:
    - kind: debt
      accountPrefixes: ["assets:debt"]
      targetPercent: 100
```

### Defaults

| Field | YAML path | Default |
|-------|-----------|---------|
| Journal path | `ledgers[].journalPath` | required |
| Frontend root | `frontend.root` | required when `frontend` is present; absent means API-only unless `--frontend-root` is given |
| Service worker | `frontend.serviceWorker` | `true` |
| Allowed hosts | `frontend.allowedHosts` | `[]` |
| Listen address | `server.listenAddress` | `127.0.0.1` |
| Listen port | `server.port` | `8080` |
| Display commodity | `configPath` file's `display.commodity` | `INR` |
| Fiscal-year start | `configPath` file's `display.fiscalYearStartMonth` | `4` |
| Gain mappings | `configPath` file's `investments.gainMappings` | empty |
| Asset classes | `configPath` file's `investments.assetClasses` | empty |

### Gain mappings

A mapping says which income and expense accounts belong to the investments at or below
an `assetAccount`:

- `gainAccounts` hold what the investments pay: interest and dividends.
- `realisedGainAccounts` (optional) hold gains and losses that the journal books when
  something is sold. An account that hledger types as `Gain` (`; type: G`) books gains
  without being listed, but only a listed one says whose gain it is when a transaction
  sells more than one holding.
- `feeAccounts` (optional) hold brokerage and other costs. They lower the profit.

Income belongs to the accounts below the mapped asset account that the transaction
increases, in proportion to value. If it increases none, as with a dividend paid into
the bank, the income belongs to the mapped asset account itself. Fees belong to the
holdings below the mapped account that the transaction decreases, else to those it
increases. Only if it moves no holding there do they belong to the money that decreases,
else increases, and without any to the mapped account. So the brokerage of a purchase and
the tax withheld from interest stay with their investment. "Increases" and "decreases" are what remains
after moves are matched: when a deposit of 100,000 is rolled over into one of 107,000,
100,000 moves and the new deposit earned 7,000.

What belongs to an asset account itself but to none of its children appears in a "Not
attributed" row, so that the rows add up to the account above them.

An unmapped income account is not income of the portfolio: what it pays into an
investment counts as money put in, and a warning names the account. The exception is a
sale in which no other holding arrives: income beside it counts as a realised gain, and a
warning says so. It does not make `@` a cost, as a mapped or `Gain` account does.

### Paths

- `journalPath` and `configPath` may be relative or absolute. Relative paths
  are resolved against the directory containing the catalog file.
- `configPath` is required for every ledger.
- Settings files referenced by `configPath` are read at startup; restart the
  backend after editing them.

### Validation

- Unknown settings are rejected at every level, naming the key, such as
  `investments.assetClases`.
- Journal path must be non-blank.
- Ledger IDs must be unique, lowercase URL-safe names. `defaultLedger` is
  optional; when present, it must name one of them. Without it, the root page
  asks the visitor to choose a ledger.
- Listen address must be a non-empty, whitespace-free hostname (per the
  allowedHosts hostname rules), IPv4 dotted decimal, bare IPv6 literal (for
  example `::1` or `::`), or the wildcard `*`. Bracketed IPv6 (`[::1]`), other
  wildcard forms (`*4`, `*6`), leading zeros in IPv4 octets, and malformed
  values are rejected.
- Port must be 1..65535; ports reject ASCII non-digits and leading zeros.
- `frontend` is catalog-only; ledger settings files reject it. It has an
  optional `serviceWorker` and `allowedHosts`, and a required `root` when the
  object is present. A missing `frontend` object means API-only mode unless
  `--frontend-root` is supplied.
- `frontend.root` and `--frontend-root` must be non-blank, control-character-free
  absolute paths. `--frontend-root` overrides the catalog root while preserving
  the other frontend settings; in an API-only catalog it enables the frontend
  with the default `serviceWorker: true` and `allowedHosts: []`. When
  `serviceWorker` is `false`, `<root>/sw-cleanup.js` must exist; a missing
  cleanup worker is a configuration/startup error.
- `frontend.allowedHosts` defaults to `[]` (accept any Host). Entries are
  ASCII hostnames/dotted IPv4 labels (nonempty labels of 1–63 characters, no
  leading/trailing hyphens, no empty labels, total length at most 253) or
  bracketed IPv6 literals, optionally with a `:port` between 1 and 65535.
  Leading zeros are rejected in ports and in IPv4 octets (a single `0` octet
  is allowed); port `0` is invalid. Bracketed IPv6 accepts full and compressed
  forms and an embedded IPv4 tail in the last group (counting as two groups);
  a single `::` must compress at least one group, multiple `::`, dots in
  non-last groups, and invalid compression are rejected. Entries must not
  contain whitespace, control characters, non-ASCII characters, or URL
  delimiters (`/`, `?`, `#`, `@`); unbracketed IPv6 and malformed brackets are
  rejected. Matching is case-insensitive. An entry with a port requires the
  request Host to carry the same port; an entry without a port ignores the
  request port.
- Fiscal-year start month must be 1..12.
- An empty `gainAccounts` list explicitly gives an asset account no gain
  accounts. Because the most specific asset-account mapping wins, this can opt a
  child account out of a broader parent mapping.
- Asset-class mappings use `equity`, `debt`, `cash`, `gold`, `hybrid`,
  `property`, or `other`.
- Asset-class account prefixes form the Investments portfolio allowlist.
  Configured prefixes include all descendants; omitted asset accounts do not
  contribute to holdings, performance, allocation, or drill-down. An empty list
  produces an empty Investments view.
- Every asset-class mapping requires a qualified `assets:` account prefix.
  Duplicate and component-prefix-overlapping mappings are rejected.
- `targetPercent` is optional. When any targets are configured, each must be
  between 0 and 100 and they must total 100. When several mappings share an
  asset class, their targets are added up.

### Frontend serving

The version-3 catalog may include a `frontend` object alongside `version`,
`server`, `defaultLedger`, and `ledgers`:

```yaml
frontend:
  root: "/srv/hedger/frontend"
  serviceWorker: true
  allowedHosts: ["ledger.example.net", "ledger.example.net:8443"]
```

When `frontend` is absent and `--frontend-root` is not passed, the server is
API-only: `/api/v1/*` works, and every other path returns plain-text `404 Not
found.` (HEAD has an empty body). `--frontend-root PATH` enables frontend
serving or replaces the catalog root.

The static frontend handler is reached only for non-API paths, after `/api` and
`/api/*` route ownership is decided:

- Only `GET` and `HEAD` are served; other methods receive `405` with
  `Allow: GET, HEAD`. Static errors are plain text and never use the API error
  envelope.
- Unsafe or malformed paths (traversal, `.` segments, encoded separators or
  traversal, backslashes, NUL/control characters, double leading slashes, or
  paths escaping the root through symlinks) receive `400` or `404` and never
  fall back to the SPA shell.
- Directories and missing files return `404`; there are no directory listings.
  An HTML navigation request to a directory path falls back to the shell only
  through the SPA rule below, while asset-looking directories return `404`.
- SPA fallback to `index.html` happens only for `GET`/`HEAD` requests that
  explicitly accept HTML (`text/html` or `application/xhtml+xml` with a
  non-zero quality) on a non-API, non-asset path. Missing asset paths and
  non-HTML requests return `404`.
- `/` and `/index.html` serve the shell. `/hedger-config.js` is generated at
  runtime as `window.__HEDGER_CONFIG__ = {"serviceWorker": <bool>};`. `/sw.js`
  serves built `sw.js` when `serviceWorker` is `true`; when `false` it serves
  `<root>/sw-cleanup.js` (which deletes `hedger-*` caches, claims clients, and
  unregisters itself). A missing `<root>/sw-cleanup.js` in that mode is a
  configuration/startup error.
- Successful static responses (`200`, `206`, `304`) carry `X-Hedger-App: 1`.
  Hashed files under `/assets/` (a `-<hash>` suffix before the extension)
  receive `Cache-Control: public, max-age=31536000, immutable`; `index.html`,
  `/`, `/sw.js`, `/hedger-config.js`, and all other static files receive
  `Cache-Control: no-cache`.

Host validation runs before both API and static routing whenever
`frontend.allowedHosts` is non-empty. A missing, malformed, duplicate, or
disallowed Host receives `403` on every route. API requests (`/api` and
`/api/*`) receive the JSON error envelope with `error.code = "host_not_allowed"`,
message `The request host is not allowed.`, and the request ID. Static requests
receive plain `text/plain; charset=utf-8` (`Host is not allowed.`, or an empty
body for HEAD). Both still carry the request's `X-Request-ID` header. Hostnames
and bracketed IPv6 literals are matched case-insensitively; the request port is
compared only when the matching allowlist entry includes one.

SSE (`GET /api/v1/ledgers/{id}/events`) is streamed directly from the API
handler with a heartbeat every 15 seconds. Event IDs encode the ledger state;
a reconnecting request carrying `Last-Event-ID` receives the current state only
when it differs. Reverse proxies must preserve `Last-Event-ID`, disable response
buffering/compression for the stream, and use a read timeout above 15 seconds.
On graceful shutdown the server keeps existing streams open for up to 10
seconds, then closes them so clients reconnect.

## Domain modules

The domain layer uses hledger types directly. There is no anti-corruption layer —
hledger *is* the domain vocabulary.

- `Snapshot` — the immutable record containing the journal, transaction list,
  account tree, and revision, with every account's type, the days with a posting or
  a market price, and the commodities the journal uses as money resolved once.
  `asOf` finds the reporting date and `throughDay` gives the ledger as it stood then.
- `Account` — account tree traversal, direct/subtree balances, valuation
  projection with completeness status. Quantities below 0.000001 are rounding
  dust and do not make a valuation partial. Amounts of the display commodity below
  that read as zero, unless the journal writes the commodity with more than six
  decimals: then only less than its smallest unit does.
- `Transaction` — the main label derived from the effects below (`income`, `expense`, `transfer`,
  `opening_balance`, `borrowing`, `repayment`, `asset_acquisition`,
  `asset_disposal`, `asset_reallocation`, `unclassified`).
- `Investment` — investment and asset-class mappings parsed from configuration.
- `InvestmentPerformance` — value, cost, income, gains, fees and rate of return of every
  part of the portfolio (see "Investment model" below).
- `NetWorth` — period-by-period net worth, assets, liabilities, KPI
  comparisons, trend points, and performance decomposition. Liabilities are
  positive when owed; an overpaid card is a negative liability and raises net
  worth. Periods that cannot be converted are left out of the performance points
  and counted in `incompletePeriods`.
- `Cashflow` — income/expense period reports with category breakdowns. Expenses
  are positive when spent and negative when a refund outweighs them, so
  `positive - negative` is always `net`. Flows are valued like Activity's (see
  below). A period with unconvertible amounts
  reports the part that converts, is marked `partial`, and lists its
  `missingCommodities`. `timelineAvailable` is false when there are income or
  expense postings and no period that contains one could convert any. The timeline
  is returned either way, so that clients can still navigate periods.
- `Activity` and `ActivityEvent` — posting-level movements and quantified
  calendars (see below).
- `Valuation` — display-commodity conversion using dated market prices. Missing
  prices produce a `Conversion` with `value = Nothing` and a populated `missing`
  set, plus a `ConversionWarning`.
- `Period` — report periods for a `Cadence` (`EveryMonth` or `EveryFiscalYear` with
  its first month), period-window math.
- `Xirr` — the XIRR solver over dated cash flows.
- `Error` — domain error types.

### Investment model

`Internal.PortfolioHistory` reads the transactions once and records the positions and
figures of every account on every day that changed them. A scope or a date is then only a
lookup and a sum. For every scope and day:

- `marketValue = purchaseCost + retainedIncome + gainLoss`
- `totalProfit = gainLoss + realisedGain + attributedIncome - fees`
- `marketValue = netContribution + totalProfit`

`purchaseCost` is what was paid for what is still held, `retainedIncome` is income that
stayed in the investment, `gainLoss` is the unrealised gain, and `netContribution` is
money put in less money taken out. A figure that depends on an unknown cost or price is
`null`, never 0. A closed holding keeps its income, realised gain, profit and return.
Income or fees without anything held have no rate of return, nor does a scope
whose first holding starts with money taken out, such as a short sale: that would be the
rate of a loan.

What an entry means:

- Cost is averaged per account and commodity. The cost of a foreign holding is fixed at
  the exchange rate of the purchase, so later currency moves are part of its gain.
- A purchase costs what `@`, `{...}` or the money in the entry says. Without any, it costs
  its market value on that day. An opening balance therefore needs a cost
  (`10 AAPL @ 150 USD`) or a price directive on or before its date; otherwise its cost is
  unknown.
- In a sale `@` is the sale price. If the entry books a gain, `@` is the cost of the holding
  whose mapping lists that gain account, as hledger requires for the entry to balance.
- Units that leave one account of the portfolio and enter another take their cost and
  retained income with them.
- A split is written as new units at no cost, `10 AAPL @ 0 USD`, or as the old units out
  and the new ones in on one account, without other postings. Either way the total cost
  stays and nothing is realised. Cash paid out for fractions belongs in an entry of its
  own; together with a reverse split it would read as a sale.
- To write a holding off, post its units to an account listed in `feeAccounts`. Posted to any
  other expense account they count as taken out at their market value, like a donation.
- Selling more than is held leaves the cost unknown, with a warning, until the holding is
  covered. Units bought beyond that start at their own cost.
- A payment in a currency without a price on or before that day makes the figures that
  depend on it unknown, with a warning that names the currency and the day.

`Internal.NetWorth.netInvestmentByDay` gives the net investment on the Net Worth page. It
follows money, not positions: income less expenses and other money from outside, each
at the value exchanged on the day of its posting.

### Reporting date

`Snapshot.asOf` answers what "now" means: the latest posting date or `P` directive
date that is not after today, or today if there is none. The application resolves
it once per request and passes it to the calculations, which never read the clock.

- Postings after it count in no figure, and later prices value nothing. They stay
  in the transaction list and the account register. A register row's balance is what
  the account holds once that row is posted, so rows after the reporting date show
  the planned balance; the account tree shows the balance on the reporting date.
- A timeline always ends with the period that contains it.
- It can move without a journal change, so the published revision is
  `<journal revision>@<reporting date>`, and the SSE stream checks every 15 seconds
  whether it moved. A transaction cursor from before is then rejected as stale.

### Fiscal years

`Application.Granularity` turns a request's `monthly` or `yearly` into a `Cadence`
with the ledger's fiscal start. Yearly therefore means the fiscal year in every
report. A year's key is the calendar year it starts in, and its figures cover all of
its months up to the reporting date: flows are the sum of its months, balances are
those at its end.

### Account types

An account's type is its declared `type:` tag, else that of its nearest declared
parent, else what hledger infers from its name. `Snapshot.accountTypeOf` answers
this for every calculation and response; nothing else looks at account names, with
the exception of opening entries described below. "Cash" always means hledger's
`Cash` type; every other asset is a holding. hledger only recognises names such as
`assets:bank`, `assets:cash`, `assets:checking`, `assets:current`, and
`assets:savings`, so declare any other cash account:

```journal
account assets:wallet  ; type: C
```

Without the declaration, spending from that account would look like selling a
holding.

### Transaction effects

`Internal.TransactionEffects` reads what a transaction does from the types and
signs of its postings. The `effects` labels, the main label, and Activity all come
from that one result.

- Postings to `Conversion` accounts are ignored. Postings of one account on the
  same side count as one when a transfer or refinancing is paired.
- **Opening or closing entry:** no posting is to an income or expense account, and
  one is to an `Equity` account with a name component that is `opening`, `closing`,
  `initial`, `starting`, or `migration`, optionally followed by `balance` or
  `balances` and a number. Several may be joined by `/`, as in the
  `equity:opening/closing balances` of `hledger close`. Other words in the
  component, as in `equity:house closing costs`, rule it out. It has no effects.
- **Holdings:** incoming ones are acquired if cash goes out or debt increases.
  Outgoing ones are disposed if cash comes in or debt decreases. One in and one
  out of different accounts is a transfer if the same units arrive that left, or if
  neither cash nor debt moves (a switch); otherwise, as in a part exchange, one is
  acquired and the other disposed. Several in with any out, or the reverse, is
  ambiguous.
- **Cash:** it matters only when no holding moves. One in and one out of different
  accounts is a transfer, unless the transaction posts income.
- **Debt:** a decrease paid from any asset is a repayment, and so is one withheld
  from income that otherwise arrives as cash. A decrease against income alone is
  forgiveness.

An entry with only income, expense, and equity postings, such as closing a year to
retained earnings, is labelled `transfer`; its income and expense still count.
Otherwise the main label is the first that applies: opening balance, asset
acquisition, disposal, transfer (`asset_reallocation` for a holding, `transfer` for cash),
refinancing (`transfer`), a loan paid out in cash, repayment, debt forgiveness
(`repayment`), income, expense, other borrowing, and borrowing reversal
(`repayment`). A donation in kind is labelled `expense`. Without effects it is
`transfer` if only cash and equity moved and `unclassified` otherwise. The kinds of
postings decide three exceptions, never their amounts:

- A disposal leads an acquisition when cash comes in or debt decreases and no cash
  goes out.
- Income leads a repayment when cash comes in.
- An expense leads income when cash goes out or debt increases and no cash comes in:
  the income is then a discount.

### Activity model

Activity is a set of four projections over posting-level effects. A transaction
can contribute to several views; each view has its own typed payload.

| View | Movement | Meaning |
|------|----------|---------|
| Assets | `Acquired` | A non-cash asset increased. |
| Assets | `Disposed` | A non-cash asset decreased. |
| Assets | `Transferred` | Value moved between asset accounts; counted once, with source and destination. |
| Liabilities | `Borrowed` | Debt increased. |
| Liabilities | `Repaid` | Debt decreased through repayment. |
| Liabilities | `Refinanced` | One debt replaced another; linked legs, not an additive third total. |
| Liabilities | `Forgiven` | Debt decreased without repayment. |
| Liabilities | `BorrowingReversed` | A borrowing was corrected or reversed. |
| Income | `Posted` / `Reversed` | Income recognised / corrected. |
| Expense | `Posted` / `Reversed` | Expense recognised / corrected (for example a refund). |

A disposal does not require proceeds: when units of a non-currency commodity
leave an asset account and the same quantity is posted to expenses (a donation,
gift, or write-off), the transaction is both a `Disposed` movement and an
expense. Currency-denominated reductions such as depreciation are not disposals,
because the asset is still owned. A commodity is a currency if a cash account
holds it or a cost or `P` directive is expressed in it, or if a liability account
holds it and it is an ISO 4217 code. Otherwise an ISO 4217 code or a symbol in
hledger's currency table counts only if the commodity is never priced itself, so a
share with the ticker `ALL` stays a share. Precious metals (`XAU`) are holdings.

An event belongs to the date of its posting, or to the transaction's date if the
posting has none; a transfer or refinancing uses its source posting's date. It is
bucketed and valued on that date. `Valuation.exchangedValue` takes an amount at its
recorded cost, or at the market price of its own commodity when the cost cannot
be converted. A one-sided event keeps the part that converts; a transfer or
refinancing is left out unless both legs convert completely.

Opening balances, equity-only movements, valuation changes without postings, and
unrecognised or ambiguous transactions are outside Activity; they remain visible
through balance, performance, or transaction views. Unknown movements are not
silently labelled transfers. Income and expense retain posted and reversed legs
separately rather than netting them before projection.

## Application modules

Thin use cases in `AppM`. No ledger calculations live here.

- `Analytics` — a facade that bundles the net-worth, cashflow, and activity
  report endpoints. It resolves request inputs, reads the snapshot, calls the
  domain, and attaches `SnapshotMetadata`.
- `Investments` — investment query orchestration with account-prefix drill-down.
- `Transactions` / `TransactionQuery` — hledger query parsing, cursor
  pagination, and transaction-page construction. Unsupported query options
  (`inacct:`, `inacctonly:`, `interval:`) are rejected; query text is capped at
  2048 characters.
- `Accounts` / `AccountRegisterQuery` — account-tree construction and register
  query with date-range filtering. Running balances include everything before the
  `from` date.
- `PageRequest` — shared pagination limits and date-range parsing.
- `Events` — waits for each store's reload generation and exposes revision and
  reload-state events to the SSE endpoint, with an ID derived from the content so
  that a returning client can tell whether it missed a change.
- `System` — health probes and the bootstrap response.
- `Internal.Cursor` — cursor encoding (revision + query fingerprint + reference
  date + ordering string).

## Infrastructure

### SnapshotStore

- State lives in one STM `TVar`:
  `NotLoaded | LoadFailed error | Fresh snapshot | Stale snapshot error`.
- `loadSnapshot` reads the journal via hledger-lib and builds a `Snapshot`.
- `reloadSnapshot` atomically publishes the result; on failure it transitions to
  `Stale` and retains the last successful snapshot.
- `readCurrentSnapshot`, `readLastReloadError`, and `readSnapshotStore` expose
  state; a generation counter wakes the SSE stream after every reload attempt.
- `JournalRevision` is an MD5 over effective source content.

### JournalWatcher

The watcher listens for filesystem events (`fsnotify`: FSEvents on macOS,
inotify on Linux) on every file that made up the current snapshot — the root
journal plus any `include`s — and on every file that matches an `include` pattern, and
asks the store to reload when one changes, appears or disappears. It
is event-driven while the journal directories exist.

- `fsnotify` watches directories, not files, so each distinct parent directory is
  watched and events are filtered down to the journal files and patterns. Other files in
  the same directory cause no reload.
- On macOS a ledger uses at most 32 watches, because the event streams of the whole
  process are limited. Beyond that, directories are covered by watching a common
  parent recursively, but never the file-system root. A recursive glob is one
  recursive watch on its base directory, plus one per symbolic link that the glob
  can pass through.
- If a directory cannot be watched, the watcher reloads and tries again after 10
  seconds.
- While a journal's parent directory is missing, the watcher retries until it
  appears, then returns to event-driven reloading.
- A save that emits several events is coalesced by a 100 ms debounce.
- After every reload the watch set is re-derived from the fresh snapshot, so new
  includes start being watched and removed ones stop.
- A snapshot lists only the files it was read from. `JournalIncludes` therefore
  scans the `include` lines of the files that can be read, so that repairing or
  creating a missing include, its directory, or a file matching a glob triggers a
  reload.
- `guardReloaderStep` logs synchronous exceptions and keeps the reloader loop
  alive while letting asynchronous exceptions (such as `ThreadKilled`) through.

## Runtime

`Runtime.Internal.Server`:

- Creates a `SnapshotStore` per ledger and loads each independently.
- Installs a `SIGHUP` handler that reloads all stores.
- Configures Warp (host, port, graceful-shutdown timeout, `SIGTERM` shutdown
  handler).
- Runs each store inside `withJournalWatcher`, with independent watcher threads.
- Supplies store readers and ledger applications to `Interface.HTTP.Catalog`,
  which owns catalog HTTP responses and scoped request dispatch.

## HTTP routes

All routes are under `/api/v1`. Every request optionally carries an
`X-Request-ID` header. A missing or invalid one, including one that is not UTF-8,
is replaced by a generated ID.

### System

```text
GET /api/v1/health/live     -> Health { status }
GET /api/v1/health/ready    -> Health { status }
GET /api/v1/ledgers         -> { defaultLedger, ledgers: [{ id, label, status }] }
GET /api/v1/ledgers/{id}/status -> { status }
GET /api/v1/ledgers/{id}/bootstrap -> Bootstrap { apiVersion, appName, fiscalYearStartMonth, metadata }
```

### Accounts

```text
GET /api/v1/ledgers/{id}/accounts/tree?commodity=
    -> AccountsTreeResponse { metadata, displayCommodity, accounts }

GET /api/v1/ledgers/{id}/accounts/{account}/register?commodity=&from=&to=&limit=&cursor=
    -> AccountRegisterResponse { metadata, displayCommodity, entries, nextCursor }
```

`account` is a URL-captured, percent-encoded account path. The register returns
postings for the account and all its descendants, newest first.

### Transactions

```text
GET /api/v1/ledgers/{id}/transactions?query=&limit=&cursor=
    -> TransactionsResponse { metadata, transactions, nextCursor }
```

- `query` is an hledger query-language text value; absent or empty matches all.
- `limit` defaults to 50, min 1, max 200.
- `cursor` is an opaque continuation token.
- Query text is capped at 2048 characters.
- Every page contains complete transaction DTOs with all postings.

### Analytics

```text
POST /api/v1/ledgers/{id}/net-worth/query   -> NetWorthResponse
POST /api/v1/ledgers/{id}/cashflow/query    -> CashflowResponse
POST /api/v1/ledgers/{id}/activity/query    -> ActivityResponse
```

Request bodies are JSON. Net worth and cashflow share an
`AnalyticsRequestDto` (`query`, `granularity`, `displayCommodity`,
`positivePeriod`, `negativePeriod`, `positiveDepth`, `negativeDepth`). Activity
uses `ActivityRequestDto` (`kind`, `range`, `period`, `query`,
`displayCommodity`, `depth`).

The Activity response selects its bucket shape by the requested `kind` and
carries typed `events` (the movements listed under "Activity model"). It also
retains the earlier `total` (negative when refunds or reversals prevail) and
the additive `increase`, `decrease`, `reallocated`,
`borrowed`, `repaid`, `forgiven`, `borrowingReversed`, `posted`, `reversed`,
`categories`, and `directions` fields. Warnings include conversion gaps and
unpaired or unsupported movements. All four kinds apply the supplied transaction
query. Transaction presentation exposes an additive `effects` list alongside the
single main `classification` label.

### Investments

```text
POST /api/v1/ledgers/{id}/investments/query -> InvestmentsResponse
```

Supports account-prefix drill-down, monthly/fiscal-year granularity, and breadcrumb
navigation within the account prefixes configured under
`investments.assetClasses`. The summary, every timeline point and every child carry the
figures of the investment model above. The last child can have `account` and `assetClass`
`null`: it holds what no child account owns.

### Events

```text
GET /api/v1/ledgers/{id}/events -> text/event-stream
```

A Server-Sent Events stream (`text/event-stream`). It emits a `revision` event
after a successful reload, a `state` event when a load fails, and a heartbeat
comment every 15 seconds otherwise. Every event has an ID that depends only on
the ledger's state, so it survives a server restart. A new connection receives
the current ID without an event; one that sends a different `Last-Event-ID`
receives the current state as an event. Graceful shutdown allows up to 10
seconds for streams before closing them. See [architecture.md](architecture.md)
for the client side and [deployment.md](deployment.md) for proxy settings.

## Error shape

HTTP errors use a nested envelope:

```json
{
  "error": {
    "code": "INVALID_QUERY",
    "message": "Query contains unsupported option: interval:",
    "requestId": "a1b2c3",
    "details": {
      "reason": "unsupported option",
      "position": 15
    }
  }
}
```

The `requestId` is generated per request and included in the envelope. The
`query` parameter is never echoed in error responses.

## Known open issues

- **Lazy exceptions can escape the error envelope.** `runAppM` forces only weak
  head normal form around `evaluate`, so an exception thrown later during JSON
  serialization can bypass the `InternalError` envelope.

## Testing

Tests use `tasty`, `tasty-hedgehog`, `tasty-hunit`, and `hedgehog`.

```text
backend/test/
  Hedger/
    ConfigSpec.hs
    Generators.hs
    SyntheticTransactions.hs
    TestHelpers.hs
    Domain/
      AccountSpec.hs
      ActivitySpec.hs
      CashflowSpec.hs
      InvestmentPerformanceSpec.hs
      InvestmentSpec.hs
      NetWorthSpec.hs
      PeriodSpec.hs
      TransactionSpec.hs
      ValuationSpec.hs
      XirrSpec.hs
    Application/
      AppMSpec.hs
      EventsSpec.hs
      TransactionQuerySpec.hs
      Internal/CursorSpec.hs
    Infrastructure/
      JournalWatcherSpec.hs
      SnapshotStoreSpec.hs
    Interface/HTTP/
      APISpec.hs
      Core/CommonSpec.hs
      Endpoints/EventsSpec.hs
    Runtime/
      ServerSpec.hs
```

Run tests:

```bash
just test-backend
# or directly:
cd backend && cabal test --offline all
```

Hedgehog properties cover account traversal and balance aggregation,
transaction classification, cursor round-trips, period-report generation, and
investment performance with generated transactions.

Shared fixtures live in `backend/test/fixtures/` and include `shared.journal`
(multiple commodities, dated prices, unit/total costs, parent/child accounts),
investment and activity fixtures, boundary fixtures (future prices, gapped
prices, ambiguous XIRR), and `malformed.journal` for error handling.

## Benchmarks

Performance-sensitive operations are benchmarked with `tasty-bench` in
`backend/benchmark/Main.hs` (Cabal suite `snapshot-bench`). See
[performance.md](performance.md) for the case list, methodology, results, and
the approaches that were measured and rejected.

```bash
cd backend && cabal bench all
```

## Naming conventions

### Type suffixes

- `*Dto` — wire transport objects.
- `*Request` / `*Response` — top-level request/response bodies.
- `*Mappings` — configuration-derived mapping types.

### Module organization

- Domain modules are pure and total: no `IO`, no `AppM`.
- Application modules are thin orchestrators in `AppM`.
- Interface modules handle HTTP translation only.
- `Internal.*` modules contain implementation details re-exported by thin public
  modules.
