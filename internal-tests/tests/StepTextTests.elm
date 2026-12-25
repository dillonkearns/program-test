module StepTextTests exposing (tests)

{-| The viewer's step list has room for a few words per step. These are about what those words are.
-}

import Effect.StepText exposing (Part(..))
import Expect
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Step text"
        [ describe "What a check looks for"
            [ query "has text \"Where is Dillon hiding?\""
                [ Words "has ", Quoted "Where is Dillon hiding?" ]
            , query "has attribute \"id\" \"scores\""
                [ Words "has ", Code "#scores" ]
            , query "has id \"scores\""
                [ Words "has ", Code "#scores" ]
            , query "has class \"title\""
                [ Words "has ", Code ".title" ]
            , query "has tag \"button\""
                [ Words "has ", Code "<button>" ]
            , query "has attribute \"aria-label\" \"Close\""
                [ Words "has ", Code "[aria-label=\"Close\"]" ]
            , query "find [ attribute \"id\" \"word\" ]"
                [ Words "find ", Code "#word" ]
            , query "has [ text \"One\", text \"Two\" ]"
                [ Words "has ", Quoted "One", Words ", ", Quoted "Two" ]
            , test "Words we don't know are left alone" <|
                \() ->
                    Effect.StepText.fromQuery "contains 3 things"
                        |> Expect.equal [ Words "contains 3 things" ]
            , test "Brackets and quotes inside the text being looked for stay as they are" <|
                \() ->
                    Effect.StepText.fromQuery "has text \"Say \\\"hi\\\" [now], please\""
                        |> Expect.equal [ Words "has ", Quoted "Say \"hi\" [now], please" ]
            ]
        , test "The plain version reads the same as the parts" <|
            \() ->
                Effect.StepText.toString [ Words "Type ", Quoted "Maya", Words " into ", Code "#name" ]
                    |> Expect.equal "Type \"Maya\" into #name"
        , describe "How long after the step before"
            [ later 0 Nothing
            , later 999 Nothing
            , later 1000 (Just "1s later")
            , later 119999 (Just "119s later")
            , later 120000 (Just "2min later")
            , later (3 * 60 * 60 * 1000) (Just "3h later")
            ]
        , describe "Time since the start"
            [ clock 0 "0:00.0"
            , clock 1299 "0:01.2"
            , clock 65400 "1:05.4"
            , clock (((60 + 2) * 60 + 3) * 1000) "1:02:03.0"
            ]
        , describe "Searching for a test"
            [ matches "" "Anything" True
            , matches "clock phone" "A phone and its Clock" True
            , matches "clock phone" "Only a clock" False
            , matches "  LOBBY " "The lobby: joining" True
            ]
        ]


query : String -> List Part -> Test
query text expected =
    test text <| \() -> Effect.StepText.fromQuery text |> Expect.equal expected


later : Int -> Maybe String -> Test
later milliseconds expected =
    test (String.fromInt milliseconds ++ "ms") <| \() -> Effect.StepText.later milliseconds |> Expect.equal expected


clock : Int -> String -> Test
clock milliseconds expected =
    test expected <| \() -> Effect.StepText.clock milliseconds |> Expect.equal expected


matches : String -> String -> Bool -> Test
matches search name expected =
    test ("\"" ++ search ++ "\" in \"" ++ name ++ "\"") <| \() -> Effect.StepText.matches search name |> Expect.equal expected
