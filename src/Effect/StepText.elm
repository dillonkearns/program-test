module Effect.StepText exposing (Part(..), clock, fromQuery, later, matches, toString)

{-| The words for each step in the test viewer.
-}


{-| A piece of the text for a step. Text that's on the screen and things you'd find in the code each get their own look, so they stand out from the words around them.
-}
type Part
    = Words String
    | Code String
    | Quoted String


toString : List Part -> String
toString parts =
    List.map
        (\part ->
            case part of
                Words text ->
                    text

                Code text ->
                    text

                Quoted text ->
                    "\"" ++ text ++ "\""
        )
        parts
        |> String.concat


type Token
    = Word String
    | Str String


{-| elm-test describes what a check looks for as `has text "Hello"` or `find [ attribute "id" "word" ]`. Say the same in fewer words.
-}
fromQuery : String -> List Part
fromQuery text =
    tokens (String.toList text) [] []
        |> toParts
        |> joinPlain


tokens : List Char -> List Char -> List Token -> List Token
tokens chars word done =
    let
        endWord : List Token
        endWord =
            if List.isEmpty word then
                done

            else
                Word (String.fromList (List.reverse word)) :: done
    in
    case chars of
        [] ->
            List.reverse endWord

        '"' :: rest ->
            let
                ( string, rest2 ) =
                    untilQuote rest []
            in
            tokens rest2 [] (Str string :: endWord)

        ' ' :: rest ->
            tokens rest [] endWord

        ',' :: rest ->
            tokens rest [] (Word "," :: endWord)

        char :: rest ->
            tokens rest (char :: word) done


untilQuote : List Char -> List Char -> ( String, List Char )
untilQuote chars string =
    case chars of
        [] ->
            ( String.fromList (List.reverse string), [] )

        '\\' :: '"' :: rest ->
            untilQuote rest ('"' :: string)

        '"' :: rest ->
            ( String.fromList (List.reverse string), rest )

        char :: rest ->
            untilQuote rest (char :: string)


toParts : List Token -> List Part
toParts list =
    case list of
        [] ->
            []

        (Word "text") :: (Str text) :: rest ->
            Quoted text :: toParts rest

        (Word "attribute") :: (Str "id") :: (Str id) :: rest ->
            Code ("#" ++ id) :: toParts rest

        (Word "attribute") :: (Str name) :: (Str value) :: rest ->
            Code ("[" ++ name ++ "=\"" ++ value ++ "\"]") :: toParts rest

        (Word "id") :: (Str id) :: rest ->
            Code ("#" ++ id) :: toParts rest

        (Word "class") :: (Str class) :: rest ->
            Code ("." ++ class) :: toParts rest

        (Word "tag") :: (Str tag) :: rest ->
            Code ("<" ++ tag ++ ">") :: toParts rest

        (Word "[") :: rest ->
            toParts rest

        (Word "]") :: rest ->
            toParts rest

        (Word word) :: rest ->
            Words word :: toParts rest

        (Str text) :: rest ->
            Quoted text :: toParts rest


{-| Put the spaces back and join neighbouring words into one piece.
-}
joinPlain : List Part -> List Part
joinPlain parts =
    List.foldl
        (\part done ->
            case ( part, done ) of
                ( Words ",", (Words previous) :: rest ) ->
                    Words (previous ++ ",") :: rest

                ( Words ",", _ ) ->
                    Words "," :: done

                ( Words word, (Words previous) :: rest ) ->
                    Words (previous ++ " " ++ word) :: rest

                ( Words word, _ :: _ ) ->
                    Words (" " ++ word) :: done

                ( _, (Words previous) :: rest ) ->
                    part :: Words (previous ++ " ") :: rest

                ( _, _ :: _ ) ->
                    part :: Words " " :: done

                ( _, [] ) ->
                    [ part ]
        )
        []
        parts
        |> List.reverse


{-| With timers folded away a long wait looks the same as a short one, so say when there was one.
-}
later : Int -> Maybe String
later milliseconds =
    let
        seconds : Int
        seconds =
            milliseconds // 1000
    in
    if seconds < 1 then
        Nothing

    else if seconds < 120 then
        Just (String.fromInt seconds ++ "s later")

    else if seconds < 2 * 60 * 60 then
        Just (String.fromInt (seconds // 60) ++ "min later")

    else
        Just (String.fromInt (seconds // (60 * 60)) ++ "h later")


{-| Time since the test started.
-}
clock : Int -> String
clock milliseconds =
    let
        twoDigits : Int -> String
        twoDigits value =
            String.padLeft 2 '0' (String.fromInt value)

        minutes : Int
        minutes =
            milliseconds // (60 * 1000)
    in
    (if minutes < 60 then
        String.fromInt minutes

     else
        String.fromInt (minutes // 60) ++ ":" ++ twoDigits (modBy 60 minutes)
    )
        ++ ":"
        ++ twoDigits (modBy 60 (milliseconds // 1000))
        ++ "."
        ++ String.fromInt (modBy 10 (milliseconds // 100))


{-| Is every word that was typed somewhere in the name?
-}
matches : String -> String -> Bool
matches search name =
    let
        name2 : String
        name2 =
            String.toLower name
    in
    String.toLower search
        |> String.words
        |> List.all (\word -> String.contains word name2)
