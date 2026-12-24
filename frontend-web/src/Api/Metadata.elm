module Api.Metadata exposing (decoder, empty)

import Data.Date as Date
import Data.Freshness as Freshness
import Data.Metadata exposing (Metadata)
import Json.Decode as Decode exposing (Decoder)


empty : Metadata
empty =
    { revision = Nothing, asOf = Nothing, freshness = Freshness.Fresh, warnings = [] }


decoder : Decoder Metadata
decoder =
    Decode.map4 Metadata
        (optional "revision" Decode.string Nothing Just)
        (optional "asOf" Date.decoder Nothing Just)
        (optional "freshness" Freshness.decoder Freshness.Fresh identity)
        (optional "warnings" (Decode.list Decode.string) [] identity)


optional : String -> Decoder a -> b -> (a -> b) -> Decoder b
optional field valueDecoder fallback wrap =
    Decode.oneOf
        [ Decode.field field valueDecoder |> Decode.map wrap
        , Decode.succeed fallback
        ]
