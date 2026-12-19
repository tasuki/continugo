module GameResultTests exposing (tests)

import Expect
import GameResult exposing (Result(..))
import Main
import Review
import Rules.Game as Game
import Rules.Position exposing (Color(..), Spot, createPlay)
import Sgf
import Test exposing (..)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


record =
    ( [ ( "RE", [ "B+R" ] ) ]
    , [ Sgf.Node (createPlay Black (Spot 200 200))
            []
            [ Sgf.Node (createPlay White (Spot 500 500)) [] []
            , Sgf.Node (createPlay White (Spot 700 700)) [] []
            ]
      ]
    )


review =
    Review.fromTrees (Tuple.second record)


root =
    Tuple.first record


game line =
    Review.line root line |> .plays |> List.reverse |> Game.fromRecord


tests : Test
tests =
    describe "Game results belong to positions"
        [ test "Back hides resignation; forward restores it" <|
            \_ ->
                let
                    final =
                        game review

                    previous =
                        Game.previous final

                    forward =
                        List.head final.record |> Maybe.map (\play -> Game.replay play previous) |> Maybe.withDefault previous
                in
                [ final, previous, forward ]
                    |> List.map (GameResult.at root review)
                    |> Expect.equal [ Resignation "B+R", Ongoing, Resignation "B+R" ]
        , test "The root result does not finish an alternative line" <|
            \_ ->
                let
                    alternative =
                        Review.selectSibling 2 1 review
                in
                GameResult.at root alternative (game alternative)
                    |> Expect.equal Ongoing
        , test "Natural completion has the same back/forward semantics" <|
            \_ ->
                let
                    final =
                        Game.empty |> Game.pass |> Maybe.andThen Game.pass |> Maybe.withDefault Game.empty
                in
                [ final, Game.previous final ]
                    |> List.map (GameResult.at [] Review.empty)
                    |> Expect.equal [ Scored, Ongoing ]
        , test "Both kinds of completion share the finished state" <|
            \_ ->
                [ Ongoing, Scored, Resignation "B+R" ]
                    |> List.map GameResult.isFinished
                    |> Expect.equal [ False, True, True ]
        , test "Resignation displays the winner, never estimated areas" <|
            \_ ->
                Main.viewScore False True (Resignation "W+R") [] Game.empty
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.find [ Selector.class "score-result" ] >> Query.has [ Selector.text "W+R" ]
                        , Query.findAll [ Selector.class "score-areas" ] >> Query.count (Expect.equal 0)
                        ]
        , test "An ongoing position has no automatic score" <|
            \_ ->
                Main.viewScore False False Ongoing [] Game.empty
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.id "score" ]
                    |> Query.count (Expect.equal 0)
        ]
