module Effect.ViewerIcon exposing (Icon(..), view)

{-| The icons in the test viewer. They're all drawn on the same 16 by 16 grid with the same line, so they look like they belong together in the step list, the timeline and the toolbar.
-}

import Html exposing (Html)
import Html.Attributes
import Svg exposing (Svg)
import Svg.Attributes


type Icon
    = Pointer
    | TextCursor
    | Keyboard
    | Eye
    | Link
    | Phone
    | Server
    | Clock
    | Bolt
    | Camera
    | Flag
    | Signal
    | ArrowLeft
    | ArrowRight
    | Warning
    | Check
    | Cross
    | ChevronLeft
    | ChevronRight
    | ChevronDown
    | Steps
    | Timeline
    | Braces
    | Grid
    | Search
    | Play
    | Pause
    | Dot


view : Int -> Icon -> Html msg
view size icon =
    Svg.svg
        [ Svg.Attributes.width (String.fromInt size)
        , Svg.Attributes.height (String.fromInt size)
        , Svg.Attributes.viewBox "0 0 16 16"
        , Svg.Attributes.fill "none"
        , Svg.Attributes.stroke "currentColor"
        , Svg.Attributes.strokeWidth "1.5"
        , Svg.Attributes.strokeLinecap "round"
        , Svg.Attributes.strokeLinejoin "round"
        , Html.Attributes.attribute "aria-hidden" "true"
        ]
        (shapes icon)


shapes : Icon -> List (Svg msg)
shapes icon =
    case icon of
        Pointer ->
            [ path "M3 2.5 13 6.4 8.8 8.4 6.8 12.8Z" ]

        TextCursor ->
            [ path "M5.5 2.5H6.8Q8 2.5 8 3.7V12.3Q8 13.5 6.8 13.5H5.5M10.5 2.5H9.2Q8 2.5 8 3.7M10.5 13.5H9.2Q8 13.5 8 12.3" ]

        Keyboard ->
            [ rect 1.5 4 13 8 1.5, path "M5.5 9.5H10.5M4.5 6.8H4.51M8 6.8H8.01M11.5 6.8H11.51" ]

        Eye ->
            [ path "M1.5 8C3.4 4.9 5.6 3.5 8 3.5S12.6 4.9 14.5 8C12.6 11.1 10.4 12.5 8 12.5S3.4 11.1 1.5 8Z", circle 8 8 1.8 ]

        Link ->
            [ path "M6.6 9.4 9.4 6.6M7.6 4.8 8.9 3.5A2.55 2.55 0 0 1 12.5 7.1L11.2 8.4M8.4 11.2 7.1 12.5A2.55 2.55 0 0 1 3.5 8.9L4.8 7.6" ]

        Phone ->
            [ rect 4 1.5 8 13 1.5, path "M7.3 12H8.7" ]

        Server ->
            [ rect 2 2.5 12 4.5 1, rect 2 9 12 4.5 1, path "M4.8 4.75H4.81M4.8 11.25H4.81" ]

        Clock ->
            [ circle 8 8 6, path "M8 4.8V8L10.2 9.4" ]

        Bolt ->
            [ path "M9 1.8 3.5 9H7.6L7 14.2 12.5 7H8.4Z" ]

        Camera ->
            [ path "M2 5.8Q2 4.8 3 4.8H4.8L5.9 3H10.1L11.2 4.8H13Q14 4.8 14 5.8V12Q14 13 13 13H3Q2 13 2 12Z", circle 8 8.8 2 ]

        Flag ->
            [ path "M4 14V2.5H12.5L10.5 5.5 12.5 8.5H4" ]

        Signal ->
            [ path "M3 13V11M6.3 13V8.5M9.6 13V6M13 13V3" ]

        ArrowLeft ->
            [ path "M13 8H3.2M7 4 3 8 7 12" ]

        ArrowRight ->
            [ path "M3 8H12.8M9 4 13 8 9 12" ]

        Warning ->
            [ path "M8 2.3 14.3 13.3H1.7ZM8 6.6V9.3M8 11.3H8.01" ]

        Check ->
            [ path "M3 8.6 6.4 12 13 4.4" ]

        Cross ->
            [ path "M4 4 12 12M12 4 4 12" ]

        ChevronLeft ->
            [ path "M10 3.5 5.5 8 10 12.5" ]

        ChevronRight ->
            [ path "M6 3.5 10.5 8 6 12.5" ]

        ChevronDown ->
            [ path "M3.5 6 8 10.5 12.5 6" ]

        Steps ->
            [ path "M6 4H14M6 8H14M6 12H14M2.5 4H2.51M2.5 8H2.51M2.5 12H2.51" ]

        Timeline ->
            [ path "M1.5 5H4M8 5H14.5M1.5 11H8M12 11H14.5", circle 6 5 1.8, circle 10 11 1.8 ]

        Braces ->
            [ path "M6 2.5C4.2 2.5 4.7 4.2 4.7 5.5S4.2 7.7 3 8C4.2 8.3 4.7 9.2 4.7 10.5S4.2 13.5 6 13.5M10 2.5C11.8 2.5 11.3 4.2 11.3 5.5S11.8 7.7 13 8C11.8 8.3 11.3 9.2 11.3 10.5S11.8 13.5 10 13.5" ]

        Grid ->
            [ rect 2 3 5 10 1, rect 9 3 5 10 1 ]

        Search ->
            [ circle 7 7 4.3, path "M10.2 10.2 13.5 13.5" ]

        Play ->
            [ filled "M5 3.2V12.8L12.8 8Z" ]

        Pause ->
            [ filled "M4.5 3.5H6V12.5H4.5ZM10 3.5H11.5V12.5H10Z" ]

        Dot ->
            [ Svg.circle [ Svg.Attributes.cx "8", Svg.Attributes.cy "8", Svg.Attributes.r "2.2", Svg.Attributes.fill "currentColor", Svg.Attributes.stroke "none" ] [] ]


path : String -> Svg msg
path d =
    Svg.path [ Svg.Attributes.d d ] []


filled : String -> Svg msg
filled d =
    Svg.path [ Svg.Attributes.d d, Svg.Attributes.fill "currentColor" ] []


circle : Float -> Float -> Float -> Svg msg
circle x y radius =
    Svg.circle
        [ Svg.Attributes.cx (String.fromFloat x)
        , Svg.Attributes.cy (String.fromFloat y)
        , Svg.Attributes.r (String.fromFloat radius)
        ]
        []


rect : Float -> Float -> Float -> Float -> Float -> Svg msg
rect x y width height radius =
    Svg.rect
        [ Svg.Attributes.x (String.fromFloat x)
        , Svg.Attributes.y (String.fromFloat y)
        , Svg.Attributes.width (String.fromFloat width)
        , Svg.Attributes.height (String.fromFloat height)
        , Svg.Attributes.rx (String.fromFloat radius)
        ]
        []
