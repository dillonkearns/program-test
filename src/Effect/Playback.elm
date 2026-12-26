module Effect.Playback exposing (frameTime, frames, glideTime, keyName, nextSpeed, speedName)

{-| The timing for playing a test by itself in the test viewer. All times are in milliseconds, at normal speed.
-}


{-| How long each of the `frames` is shown.
-}
frameTime : number
frameTime =
    80


{-| A step can be followed by a minute of a clock ticking, or by half a second of animation. Given when the step happened, and the index and time of everything it led to, pick the ones to show so you can see it move without waiting for it: at the speed it really has, but never for much longer than a second.
-}
frames : Int -> List ( Int, Int ) -> List Int
frames startedAt events =
    let
        endedAt : Int
        endedAt =
            List.map Tuple.second events |> List.maximum |> Maybe.withDefault startedAt

        count : Int
        count =
            clamp 1 17 ((endedAt - startedAt) // frameTime)

        rightAway : Int
        rightAway =
            startedAt + 150

        times : List Int
        times =
            List.range 1 count
                |> List.map (\index -> startedAt + (endedAt - startedAt) * index // count)
                |> List.filter (\time -> time > rightAway)
                |> (::) (min endedAt rightAway)
    in
    pickFrames times events Nothing []


pickFrames : List Int -> List ( Int, Int ) -> Maybe Int -> List Int -> List Int
pickFrames times events latest picked =
    case ( times, events ) of
        ( [], _ ) ->
            List.reverse picked

        ( time :: _, ( index, happenedAt ) :: laterEvents ) ->
            if happenedAt <= time then
                pickFrames times laterEvents (Just index) picked

            else
                pickFrames (List.drop 1 times) events Nothing (add latest picked)

        ( _ :: _, [] ) ->
            List.reverse (add latest picked)


add : Maybe a -> List a -> List a
add maybe list =
    case maybe of
        Just value ->
            value :: list

        Nothing ->
            list


{-| How long the pointer takes to go this many pixels.
-}
glideTime : Float -> Float
glideTime distance =
    clamp 180 620 (180 + distance * 0.8)


{-| Slow enough to follow, normal, and two that are for getting somewhere.
-}
nextSpeed : Float -> Float
nextSpeed speed =
    if speed < 0.9 then
        1

    else if speed < 1.9 then
        2

    else if speed < 3.9 then
        4

    else
        0.5


speedName : Float -> String
speedName speed =
    if speed < 0.9 then
        "½×"

    else
        String.fromInt (round speed) ++ "×"


{-| What it says on the key.
-}
keyName : List String -> String -> String
keyName held key =
    held
        ++ [ case key of
                " " ->
                    "Space"

                "ArrowLeft" ->
                    "←"

                "ArrowRight" ->
                    "→"

                "ArrowUp" ->
                    "↑"

                "ArrowDown" ->
                    "↓"

                "Escape" ->
                    "Esc"

                _ ->
                    if String.length key == 1 then
                        String.toUpper key

                    else
                        key
           ]
        |> String.join "+"
