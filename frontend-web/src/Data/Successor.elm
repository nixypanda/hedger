module Data.Successor exposing (find)

{-| Ledger records carry no identifier, so an open one has to be recognised
again by its contents after a reload.
-}


{-| Find what became of a record that was on screen before a reload.

`identity` is what makes two records the same; it leaves out derived values such
as a running balance. Records that share it are told apart by their order. An
edited record is recognised when most of its `traits` survived in exactly one
record that is new: otherwise a deleted record would be replaced by an unrelated
one that merely looks like it.

-}
find :
    { identity : record -> identity
    , traits : record -> List String
    }
    -> { before : List record, after : List record }
    -> record
    -> Maybe record
find config { before, after } record =
    let
        alike =
            List.filter (\other -> config.identity other == config.identity record)

        resembles other =
            2 * survivingTraits other > List.length (config.traits record)

        survivingTraits other =
            List.map2 (==) (config.traits record) (config.traits other)
                |> List.filter Basics.identity
                |> List.length
    in
    case List.drop (positionOf record (alike before)) (alike after) of
        unchanged :: _ ->
            Just unchanged

        [] ->
            case List.filter resembles (newRecords config.identity before after) of
                [ edited ] ->
                    Just edited

                _ ->
                    Nothing


{-| The records of the later list that are left once each earlier record has
claimed one of the same identity.
-}
newRecords : (record -> identity) -> List record -> List record -> List record
newRecords identity before after =
    List.foldl (\record unclaimed -> removeFirst (identity record) identity unclaimed) after before


removeFirst : identity -> (record -> identity) -> List record -> List record
removeFirst wanted identity records =
    case records of
        [] ->
            []

        first :: rest ->
            if identity first == wanted then
                rest

            else
                first :: removeFirst wanted identity rest


positionOf : record -> List record -> Int
positionOf record records =
    records
        |> List.indexedMap Tuple.pair
        |> List.filter (Tuple.second >> (==) record)
        |> List.head
        |> Maybe.map Tuple.first
        |> Maybe.withDefault 0
