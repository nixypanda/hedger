module Hedger.Application.Common (
    SnapshotMetadata (..),
    SnapshotFreshness (..),
    metadataFor,
    LedgerClassifier (..),
    ledgerClassifier,
) where

import Data.Text (Text)

import Hledger.Data.Types qualified as Hledger

import Hedger.Application.AppM (SnapshotContext (..), SnapshotFreshness (..))
import Hedger.Domain.ActivityEvent (activityLabelsFor)
import Hedger.Domain.Snapshot (Snapshot (..), accountTypeOf)
import Hedger.Domain.Transaction (TransactionClassification, classificationFor)

-- | What the ledger's own account types say about its accounts and transactions.
data LedgerClassifier = LedgerClassifier
    { accountType :: Text -> Maybe Hledger.AccountType
    , classification :: Hledger.Transaction -> TransactionClassification
    , effects :: Hledger.Transaction -> [Text]
    }

ledgerClassifier :: Snapshot -> LedgerClassifier
ledgerClassifier snapshot =
    LedgerClassifier
        { accountType = accountTypeOf snapshot
        , classification = classificationFor snapshot
        , effects = activityLabelsFor snapshot
        }

data SnapshotMetadata = SnapshotMetadata
    { ledgerId :: Text
    , revision :: Text
    , freshness :: SnapshotFreshness
    }

metadataFor :: SnapshotContext -> SnapshotMetadata
metadataFor context =
    SnapshotMetadata
        { ledgerId = context.ledgerId
        , revision = context.snapshot.revision
        , freshness = context.freshness
        }
