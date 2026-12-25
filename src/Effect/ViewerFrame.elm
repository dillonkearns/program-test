module Effect.ViewerFrame exposing (setFragment)

import Elm.Kernel.ViewerFrame
import Task exposing (Task)


{-| Change the fragment of the URL of an iframe, without adding to the browser history.
-}
setFragment : { iframeId : String, fragment : String } -> Task Never ()
setFragment { iframeId, fragment } =
    Elm.Kernel.ViewerFrame.setFragment iframeId fragment
