module Hedger.Domain.Internal.Account (
    DisplayDepth (..),
    displayDepthValue,
    parseDisplayDepth,
) where

-- | A depth to collapse account names to. Bounded to the four supported levels.
data DisplayDepth
    = Depth1
    | Depth2
    | Depth3
    | Depth4
    deriving stock (Eq, Ord, Show, Enum, Bounded)

displayDepthValue :: DisplayDepth -> Int
displayDepthValue depth =
    case depth of
        Depth1 -> 1
        Depth2 -> 2
        Depth3 -> 3
        Depth4 -> 4

parseDisplayDepth :: Int -> Maybe DisplayDepth
parseDisplayDepth value =
    case value of
        1 -> Just Depth1
        2 -> Just Depth2
        3 -> Just Depth3
        4 -> Just Depth4
        _ -> Nothing
