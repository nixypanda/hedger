module Hedger.Application.Common (
    SnapshotMetadata (..),
    SnapshotFreshness (..),
    metadataFor,
    LedgerClassifier (..),
    ledgerClassifier,
) where

import Data.Text (Text)
import Data.Time (Day)

import Hledger.Data.Types qualified as Hledger

import Hedger.Application.AppM (
    SnapshotContext (..),
    SnapshotFreshness (..),
    publishedRevision,
 )
import Hedger.Domain.ActivityEvent (activityLabelsFor)
import Hedger.Domain.Snapshot (accountTypeOf, throughDay)
import Hedger.Domain.Transaction (TransactionClassification, classificationFor)

-- | What the ledger's own account types say about its accounts and transactions.
data LedgerClassifier = LedgerClassifier
    { accountType :: Text -> Maybe Hledger.AccountType
    , classification :: Hledger.Transaction -> TransactionClassification
    , effects :: Hledger.Transaction -> [Text]
    }

ledgerClassifier :: SnapshotContext -> LedgerClassifier
ledgerClassifier context =
    LedgerClassifier
        { accountType = accountTypeOf snapshot
        , classification = classificationFor snapshot
        , effects = activityLabelsFor snapshot
        }
  where
    snapshot = throughDay context.asOfDay context.snapshot

data SnapshotMetadata = SnapshotMetadata
    { ledgerId :: Text
    , revision :: Text
    , asOfDay :: Day
    , freshness :: SnapshotFreshness
    }

metadataFor :: SnapshotContext -> SnapshotMetadata
metadataFor context =
    SnapshotMetadata
        { ledgerId = context.ledgerId
        , revision = publishedRevision context.asOfDay context.snapshot
        , asOfDay = context.asOfDay
        , freshness = context.freshness
        }
