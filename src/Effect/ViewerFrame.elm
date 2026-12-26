module Effect.ViewerFrame exposing (Rect, Target(..), drawn, locate, setFragment, typeText)

{-| What the test viewer does with the iframes that have the clients in them.
-}

import Elm.Kernel.ViewerFrame
import Task exposing (Task)


{-| In pixels of the client's own window, no matter how small it's drawn.
-}
type alias Rect =
    { x : Float, y : Float, width : Float, height : Float }


type Target
    = Element String
    | -- The button that submits this form
      SubmitButton String
    | LinkTo String
    | -- Only see where it is, without scrolling to it
      Unmoved String


{-| Change the fragment of the URL of an iframe, which is the step that it shows, without adding to the browser history.
-}
setFragment : { iframeId : String, stepIndex : Int } -> Task Never ()
setFragment { iframeId, stepIndex } =
    Elm.Kernel.ViewerFrame.setFragment iframeId stepIndex


{-| Wait until the iframe shows this step, scroll to an element in it and see where it is.
-}
locate : { iframeId : String, stepIndex : Int } -> Target -> Task () Rect
locate { iframeId, stepIndex } target =
    case target of
        Element id ->
            Elm.Kernel.ViewerFrame.locate iframeId stepIndex "id" id Rect

        SubmitButton formId ->
            Elm.Kernel.ViewerFrame.locate iframeId stepIndex "form" formId Rect

        LinkTo href ->
            Elm.Kernel.ViewerFrame.locate iframeId stepIndex "link" href Rect

        Unmoved id ->
            Elm.Kernel.ViewerFrame.locate iframeId stepIndex "still" id Rect


{-| Put text in a field letter by letter. It's only for show: the app in the iframe doesn't know about it, and shows the real thing in the next step.
-}
typeText : { iframeId : String, stepIndex : Int } -> { fieldId : String, text : String, milliseconds : Float } -> Task Never ()
typeText { iframeId, stepIndex } { fieldId, text, milliseconds } =
    Elm.Kernel.ViewerFrame.typeText iframeId stepIndex fieldId text milliseconds


{-| Wait until what's in the model now is on the screen. In a tab that you can't see, that's once you look at it again.
-}
drawn : Task Never ()
drawn =
    Elm.Kernel.ViewerFrame.drawn
