module PlaybackTests exposing (tests)

{-| How a test plays by itself: which screens to show between two steps, and how long things take.
-}

import Effect.Playback
import Expect
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Playback"
        [ describe "What to show after a step"
            [ test "Nothing, if it didn't lead to anything" <|
                \() -> Effect.Playback.frames 0 [] |> Expect.equal []
            , test "A quick answer from the server shows up at once" <|
                \() -> Effect.Playback.frames 1000 [ ( 4, 1000 ), ( 5, 1050 ), ( 6, 1100 ) ] |> Expect.equal [ 6 ]
            , test "What a click did right away comes before a long wait" <|
                \() ->
                    Effect.Playback.frames 0 [ ( 1, 10 ), ( 2, 60000 ) ]
                        |> Expect.equal [ 1, 2 ]
            , test "A minute of a ticking clock is over in a moment, and ends where it should" <|
                \() ->
                    let
                        shown : List Int
                        shown =
                            Effect.Playback.frames 0 (List.map (\index -> ( index, index * 100 )) (List.range 1 600))
                    in
                    Expect.all
                        [ List.length >> Expect.atMost 20
                        , List.length >> Expect.atLeast 15
                        , List.reverse >> List.head >> Expect.equal (Just 600)
                        , \list -> Expect.equal (List.sort list) list
                        ]
                        shown
            , test "Half a second of animation takes about half a second" <|
                \() ->
                    Effect.Playback.frames 0 (List.map (\index -> ( index, index * 16 )) (List.range 1 31))
                        |> List.length
                        |> Expect.all [ Expect.atLeast 5, Expect.atMost 8 ]
            ]
        , describe "The pointer"
            [ test "It takes longer to get somewhere far away" <|
                \() -> Effect.Playback.glideTime 600 |> Expect.greaterThan (Effect.Playback.glideTime 60)
            , test "But never long" <|
                \() -> Effect.Playback.glideTime 5000 |> Expect.atMost 650
            ]
        , describe "Names of keys"
            [ key [] "Enter" "Enter"
            , key [] "ArrowLeft" "←"
            , key [] " " "Space"
            , key [ "Ctrl", "Shift" ] "k" "Ctrl+Shift+K"
            ]
        , test "The speeds go round" <|
            \() ->
                List.foldl (\_ speed -> Effect.Playback.nextSpeed speed) 1 (List.range 1 4)
                    |> Expect.within (Expect.Absolute 0.001) 1
        ]


key : List String -> String -> String -> Test
key held name expected =
    test expected (\() -> Effect.Playback.keyName held name |> Expect.equal expected)
