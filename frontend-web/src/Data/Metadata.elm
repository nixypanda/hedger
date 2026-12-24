module Data.Metadata exposing (Metadata)

import Data.Date exposing (Date)
import Data.Freshness exposing (Freshness)


type alias Metadata =
    { revision : Maybe String
    , asOf : Maybe Date
    , freshness : Freshness
    , warnings : List String
    }
