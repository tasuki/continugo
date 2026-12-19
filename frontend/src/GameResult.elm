module GameResult exposing (Result(..), at, isFinished)

import Review
import Rules.Game as Game
import Sgf


type Result
    = Ongoing
    | Scored
    | Resignation String


{-| SGF's root result belongs to the end of the main line, not every position
or variation in the record. Natural completion belongs to the position itself.
-}
at : List Sgf.Property -> Review.Model -> Game.Game -> Result
at root review game =
    let
        atMainEnd =
            List.all ((==) 0) review.selected
                && List.length game.record
                == List.length review.selected

        resignation =
            root
                |> List.filter (Tuple.first >> (==) "RE")
                |> List.concatMap Tuple.second
                |> List.filter (String.endsWith "+R")
                |> List.head
    in
    case ( atMainEnd, resignation ) of
        ( True, Just result ) ->
            Resignation result

        _ ->
            if Game.isFinished game then
                Scored

            else
                Ongoing


isFinished : Result -> Bool
isFinished result =
    result /= Ongoing
