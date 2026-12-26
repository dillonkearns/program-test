module Effect.Note exposing (Rect, arrow, captionWidth, place, readingTime, size)

{-| Where the notes from `Effect.Test.explain` go in the test viewer, and how long they stay. Everything is in pixels of the viewer.
-}


type alias Rect =
    { x : Float, y : Float, width : Float, height : Float }


type alias Text a =
    { a | title : String, why : String }


{-| How long a note stays before anything happens, in milliseconds. Enough to look up, read it at a comfortable pace, and see what it's about.
-}
readingTime : Text a -> Float
readingTime { title, why } =
    clamp 1700 8500 (800 + 40 * toFloat (String.length title + String.length why))


captionWidth : Float
captionWidth =
    600


{-| We decide where a note goes before it's drawn, so this is an estimate that leaves a little room.
-}
size : Float -> Text a -> { width : Float, height : Float }
size maxWidth { title, why } =
    let
        padding : Float
        padding =
            32

        -- Wider for longer texts, so they don't get very tall
        ideal : Float
        ideal =
            if String.length why > 110 then
                350

            else
                290

        textWidth : Float
        textWidth =
            max (titleLetter * toFloat (String.length title)) (letter * toFloat (String.length why)) + 2

        width : Float
        width =
            (if maxWidth >= captionWidth then
                captionWidth

             else
                min maxWidth ideal
            )
                |> min (textWidth + padding)
    in
    { width = width
    , height = 24 + 21 * toFloat (lines ((width - padding) / titleLetter) title + lines ((width - padding) / letter) why)
    }


letter : Float
letter =
    7.3


titleLetter : Float
titleLetter =
    8


{-| How many lines a text takes if this many letters fit on one.
-}
lines : Float -> String -> Int
lines perLine text =
    String.words text
        |> List.filter (\word -> word /= "")
        |> List.foldl
            (\word ( count, used ) ->
                let
                    length : Float
                    length =
                        toFloat (String.length word)
                in
                if count > 0 && used + 1 + length <= perLine then
                    ( count, used + 1 + length )

                else
                    ( count + max 1 (ceiling (length / max 1 perLine)), length )
            )
            ( 0, 0 )
        |> Tuple.first


{-| Close enough to `target` to see that they belong together, without covering it or anything in `avoid`. It would rather not cover the `screens` either.

It depends on nothing else, and covering less never makes a place worse, so a note that's in a good place stays there when there's more to avoid.

-}
place :
    { stage : { width : Float, height : Float }
    , bubble : { width : Float, height : Float }
    , target : Rect
    , avoid : List Rect
    , screens : List Rect
    }
    -> Rect
place { stage, bubble, target, avoid, screens } =
    let
        toRect : Float -> Float -> Rect
        toRect x y =
            { x = x, y = y, width = bubble.width, height = bubble.height }

        area : Float
        area =
            max 1 (bubble.width * bubble.height)

        covered : Rect -> Rect -> Float
        covered rect other =
            overlap rect other / area

        badness : Rect -> Float
        badness rect =
            abs (distance rect target - idealDistance)
                + (List.map (covered rect) screens |> List.sum |> (*) 400)
                + (List.map (pad 12 >> covered rect) (target :: avoid)
                    |> List.map
                        (\part ->
                            if part > 0 then
                                1000 + part * 10000

                            else
                                0
                        )
                    |> List.sum
                  )
    in
    List.concatMap
        (\x -> List.map (toRect x) (positions stage.height bubble.height))
        (positions stage.width bubble.width)
        |> List.foldl
            (\rect best ->
                let
                    score : Float
                    score =
                        badness rect
                in
                case best of
                    Just ( bestScore, _ ) ->
                        if score < bestScore then
                            Just ( score, rect )

                        else
                            best

                    Nothing ->
                        Just ( score, rect )
            )
            Nothing
        |> Maybe.map Tuple.second
        |> Maybe.withDefault (toRect 0 0)


{-| Room for an arrow.
-}
idealDistance : Float
idealDistance =
    44


positions : Float -> Float -> List Float
positions available length =
    let
        margin : Float
        margin =
            10

        last : Float
        last =
            available - length - margin
    in
    if last <= margin then
        [ max 0 ((available - length) / 2) ]

    else
        List.range 0 (floor ((last - margin) / 24))
            |> List.map (\index -> margin + 24 * toFloat index)
            |> (\list -> list ++ [ last ])


pad : Float -> Rect -> Rect
pad amount rect =
    { x = rect.x - amount, y = rect.y - amount, width = rect.width + 2 * amount, height = rect.height + 2 * amount }


overlap : Rect -> Rect -> Float
overlap a b =
    max 0 (min (a.x + a.width) (b.x + b.width) - max a.x b.x)
        * max 0 (min (a.y + a.height) (b.y + b.height) - max a.y b.y)


distance : Rect -> Rect -> Float
distance a b =
    let
        x : Float
        x =
            max 0 (max (b.x - a.x - a.width) (a.x - b.x - b.width))

        y : Float
        y =
            max 0 (max (b.y - a.y - a.height) (a.y - b.y - b.height))
    in
    sqrt (x * x + y * y)


{-| From the edge of the note to just before the edge of the element, along the shortest way between them.
-}
arrow : Rect -> Rect -> Maybe { fromX : Float, fromY : Float, toX : Float, toY : Float }
arrow from to =
    let
        ( fromX, toX ) =
            closest from.x from.width to.x to.width

        ( fromY, toY ) =
            closest from.y from.height to.y to.height

        length : Float
        length =
            distance from to
    in
    if length < 24 then
        Nothing

    else
        Just
            { fromX = fromX + (toX - fromX) * 4 / length
            , fromY = fromY + (toY - fromY) * 4 / length
            , toX = toX - (toX - fromX) * 6 / length
            , toY = toY - (toY - fromY) * 6 / length
            }


{-| In one direction: where the arrow leaves and where it ends. If they're next to each other it's in the middle of the part they share.
-}
closest : Float -> Float -> Float -> Float -> ( Float, Float )
closest from fromLength to toLength =
    if from + fromLength < to then
        ( from + fromLength, to )

    else if to + toLength < from then
        ( from, to + toLength )

    else
        let
            middle : Float
            middle =
                (max from to + min (from + fromLength) (to + toLength)) / 2
        in
        ( middle, middle )
