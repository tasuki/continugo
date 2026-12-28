module SgfImportTests exposing (tests)

import Expect
import Html.Attributes as HA
import Main
import Rules.Board as Board
import Test exposing (..)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


tests : Test
tests =
    describe "SGF file import"
        [ test "Imported games retain their size, full record and metadata" <|
            \_ ->
                [ 9, 13, 19 ]
                    |> List.map
                        (\size ->
                            Main.decodeImport ("(;FF[9071]GM[9071]SZ[" ++ String.fromInt size ++ "]PB[Trainer];B[bWdS];W[])")
                                |> Result.map
                                    (\( board, record ) ->
                                        ( Board.size board, List.length record.plays, List.member ( "PB", [ "Trainer" ] ) record.root )
                                    )
                        )
                    |> Expect.equal [ Ok ( 9, 2, True ), Ok ( 13, 2, True ), Ok ( 19, 2, True ) ]
        , test "Blank, malformed, and invalid-size imports return errors" <|
            \_ ->
                [ "", " \n\t", "invalid", "(;FF[9071]GM[9071]SZ[0])", "(;FF[9071]GM[9071]SZ[501])" ]
                    |> List.map Main.decodeImport
                    |> Expect.equal
                        [ Err "SGF text is empty"
                        , Err "SGF text is empty"
                        , Err "Invalid SGF entry 1: invalid"
                        , Err "Invalid SGF board size"
                        , Err "Invalid SGF board size"
                        ]
        , test "Pasting SGF submits it immediately without confirmation" <|
            \_ ->
                let
                    sgf =
                        "(;FF[9071]GM[9071]SZ[9];B[bWdS])"
                in
                Main.viewNewGames { setup = Main.defaultPlaySetup, botAvailable = True, sgfError = Nothing }
                    |> Query.fromHtml
                    |> Query.find [ Selector.id "sgf-paste" ]
                    |> Event.simulate (Event.input sgf)
                    |> Event.expect (Main.SgfLoaded sgf)
        , test "The menu has an SGF picker/drop target and displays import errors" <|
            \_ ->
                Main.viewNewGames { setup = Main.defaultPlaySetup, botAvailable = True, sgfError = Just "Bad SGF" }
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.find [ Selector.id "sgf-dropzone" ]
                            >> Query.has [ Selector.tag "button", Selector.text "Open or drop SGF" ]
                        , Query.find [ Selector.id "sgf-file" ]
                            >> Query.has [ Selector.tag "input", Selector.attribute (HA.type_ "file"), Selector.attribute (HA.accept ".sgf") ]
                        , Query.find [ Selector.attribute (HA.attribute "role" "alert") ]
                            >> Query.has [ Selector.text "Bad SGF" ]
                        ]
        ]
