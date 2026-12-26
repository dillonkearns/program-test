module NoteTests exposing (tests)

{-| Where the notes from `Effect.Test.explain` go in the test viewer, and how long they stay.
-}

import Effect.Note exposing (Rect)
import Expect
import Test exposing (Test, describe, test)


stage : { width : Float, height : Float }
stage =
    { width = 1100, height = 700 }


bubble : { width : Float, height : Float }
bubble =
    { width = 300, height = 100 }


overlaps : Rect -> Rect -> Bool
overlaps a b =
    a.x < b.x + b.width && b.x < a.x + a.width && a.y < b.y + b.height && b.y < a.y + a.height


isOnStage : Rect -> Bool
isOnStage rect =
    rect.x >= 0 && rect.y >= 0 && rect.x + rect.width <= stage.width && rect.y + rect.height <= stage.height


place : { target : Rect, avoid : List Rect, screens : List Rect } -> Rect
place { target, avoid, screens } =
    Effect.Note.place { stage = stage, bubble = bubble, target = target, avoid = avoid, screens = screens }


tests : Test
tests =
    describe "Notes"
        [ describe "Beside an element"
            ([ ( "in the middle", Rect 500 300 80 40 )
             , ( "in the top left corner", Rect 0 0 60 40 )
             , ( "in the bottom right corner", Rect 1040 660 60 40 )
             , ( "as tall as the stage", Rect 400 0 200 700 )
             ]
                |> List.map
                    (\( name, target ) ->
                        test ("One that's " ++ name ++ " stays visible") <|
                            \() ->
                                place { target = target, avoid = [], screens = [] }
                                    |> Expect.all
                                        [ isOnStage >> Expect.equal True
                                        , overlaps target >> Expect.equal False
                                        ]
                    )
            )
        , test "It goes somewhere else when it would cover what gets pressed next" <|
            \() ->
                let
                    target : Rect
                    target =
                        Rect 500 300 80 40

                    firstChoice : Rect
                    firstChoice =
                        place { target = target, avoid = [], screens = [] }

                    pressed : Rect
                    pressed =
                        Rect (firstChoice.x + 100) (firstChoice.y + 30) 60 30
                in
                place { target = target, avoid = [ pressed ], screens = [] }
                    |> Expect.all
                        [ overlaps pressed >> Expect.equal False
                        , overlaps target >> Expect.equal False
                        , isOnStage >> Expect.equal True
                        ]
        , test "It stays where it is when something gets pressed that it doesn't cover" <|
            \() ->
                let
                    target : Rect
                    target =
                        Rect 500 300 80 40
                in
                place { target = target, avoid = [ Rect 20 640 60 30 ], screens = [] }
                    |> Expect.equal (place { target = target, avoid = [], screens = [] })
        , test "It goes next to the screen rather than on it, if there's room close by" <|
            \() ->
                let
                    screen : Rect
                    screen =
                        Rect 20 20 300 600
                in
                place { target = Rect 230 300 80 40, avoid = [], screens = [ screen ] }
                    |> overlaps screen
                    |> Expect.equal False
        , test "On a stage that's too small for it, it's still inside" <|
            \() ->
                Effect.Note.place
                    { stage = { width = 280, height = 90 }, bubble = bubble, target = Rect 10 10 20 20, avoid = [], screens = [] }
                    |> Expect.all [ .x >> Expect.atLeast 0, .y >> Expect.atLeast 0 ]
        , describe "The arrow"
            [ test "goes from the edge of the note to just before the element" <|
                \() ->
                    Effect.Note.arrow (Rect 0 0 100 100) (Rect 200 40 50 20)
                        |> Expect.equal (Just { fromX = 104, fromY = 50, toX = 194, toY = 50 })
            , test "is left out when they're too close" <|
                \() -> Effect.Note.arrow (Rect 0 0 100 100) (Rect 110 40 50 20) |> Expect.equal Nothing
            ]
        , describe "The size"
            [ test "More text makes it taller, not wider than the stage" <|
                \() ->
                    let
                        long : { width : Float, height : Float }
                        long =
                            Effect.Note.size 260 { title = "Title", why = String.repeat 30 "word " }
                    in
                    Expect.all
                        [ .width >> Expect.atMost 260
                        , .height >> Expect.greaterThan (Effect.Note.size 260 { title = "Title", why = "word" }).height
                        ]
                        long
            , test "A short note is as small as it can be" <|
                \() -> (Effect.Note.size 1000 { title = "Hi", why = "" }).width |> Expect.lessThan 200
            ]
        , describe "Time to read it"
            [ test "Even a short one doesn't just flash by" <|
                \() -> Effect.Note.readingTime { title = "Hi", why = "" } |> Expect.atLeast 1500
            , test "A sentence takes a few seconds" <|
                \() ->
                    Effect.Note.readingTime
                        { title = "Sam chooses where to dive", why = "Everyone sees the guess move, but only Dillon knows the real spot." }
                        |> Expect.all [ Expect.atLeast 3500, Expect.atMost 6500 ]
            , test "A very long one doesn't stop the show" <|
                \() -> Effect.Note.readingTime { title = "", why = String.repeat 400 "word " } |> Expect.atMost 9000
            ]
        ]
