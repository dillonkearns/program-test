module Effect.Test exposing
    ( start, testGroup, Config, connectFrontend, FrontendApp, BackendApp, HttpRequest, HttpResponse(..), RequestedBy(..), PortToJs, PortToJsBytes, FileData, FileUpload(..), MultipleFilesUpload(..), uploadBytesFile, uploadStringFile, Data, FileContents(..)
    , FrontendActions, backendUpdate, fastForward, group, collapsableGroup, andThen, websocketSendString, websocketClose, WebsocketState, EndToEndTest, Action, HttpBody(..), HttpPart(..), DelayInMs, KeyEvent, KeyOptions(..), PointerEvent, PointerOptions(..)
    , explain, caption, beside, NotePosition
    , checkState, checkBackend, toTest, toSnapshots, toTimeline, Timeline, TimelineStep, TimelineFrontend
    , fakeNavigationKey, viewer, Msg, Model, viewerWith, ViewerWith, startViewer, addStringFile, addStringFiles, addBytesFile, addBytesFiles, addTexture, addTextureWithOptions, addTextures, addTexturesWithOptions
    , startHeadless, HeadlessMsg, getTestResults
    , Button(..), WheelOptions(..), DeltaMode(..), CurrentTimeline, EventFrontend, EventType, FileLoadError, FileLoadErrorType(..), MouseEvent, OverlayPosition, TestError, Touch, TouchEvent, Latency
    , configForApplication, configForDocument, configForElement, configForSandbox
    )

{-|


## Setting up end to end tests

@docs start, testGroup, Config, connectFrontend, FrontendApp, BackendApp, HttpRequest, HttpResponse, RequestedBy, PortToJs, PortToJsBytes, FileData, FileUpload, MultipleFilesUpload, uploadBytesFile, uploadStringFile, Data, FileContents


## Control the tests

@docs FrontendActions, backendUpdate, fastForward, group, collapsableGroup, andThen, websocketSendString, websocketClose, WebsocketState, EndToEndTest, Action, HttpBody, HttpPart, DelayInMs, KeyEvent, KeyOptions, PointerEvent, PointerOptions


## Explain the test

@docs explain, caption, beside, NotePosition


## Check the current state

@docs checkState, checkBackend, toTest, toSnapshots, toTimeline, Timeline, TimelineStep, TimelineFrontend


## Test viewer

Sometimes it's hard to tell what's going on in an end to end test. One way to make this easier to use the `viewer` function. It's like a test runner for your browser that also lets you see the frontend of an app as simulated inputs are being triggered.

@docs fakeNavigationKey, viewer, Msg, Model, viewerWith, ViewerWith, startViewer, addStringFile, addStringFiles, addBytesFile, addBytesFiles, addTexture, addTextureWithOptions, addTextures, addTexturesWithOptions


## Test runner

If you want to just run the end to end tests to make sure they work, or automatically check that they pass in your CI pipeline then you can setup a headless test runner with this function:

@docs startHeadless, HeadlessMsg, getTestResults


## Types

@docs Button, WheelOptions, DeltaMode, CurrentTimeline, EventFrontend, EventType, FileLoadError, FileLoadErrorType, MouseEvent, OverlayPosition, TestError, Touch, TouchEvent, Latency


## Setting up end-to-end tests for non-Lamdera apps

@docs configForApplication, configForDocument, configForElement, configForSandbox

-}

import Array exposing (Array)
import Base64
import Browser exposing (UrlRequest(..))
import Browser.Dom
import Browser.Events
import Browser.Navigation
import Bytes exposing (Bytes)
import Bytes.Decode
import Bytes.Encode
import DebugParser exposing (ElmValue(..), ExpandableValue(..), SequenceType(..))
import Dict as RegularDict
import Duration exposing (Duration)
import Effect.Browser.Dom exposing (HtmlId)
import Effect.Browser.Navigation
import Effect.Command exposing (BackendOnly, FrontendOnly)
import Effect.Http
import Effect.Internal exposing (Command(..), File, NavigationKey(..), Task(..))
import Effect.Lamdera exposing (ClientId, SessionId)
import Effect.Note
import Effect.Playback
import Effect.Snapshot exposing (Snapshot)
import Effect.StepText exposing (Part(..))
import Effect.Subscription exposing (Subscription)
import Effect.TreeView exposing (CollapsedField(..), PathNode)
import Effect.ViewerFrame exposing (Rect, Target(..))
import Effect.ViewerIcon as Icon exposing (Icon)
import Effect.ViewerStyle
import Effect.WebGL.Texture
import Effect.Websocket
import Expect exposing (Expectation)
import Html exposing (Html)
import Html.Attributes
import Html.Events
import Html.Keyed
import Html.Lazy
import Http
import Json.Decode
import Json.Encode
import Lamdera.Debug
import List.Nonempty exposing (Nonempty(..))
import Math.Matrix4 as Mat4
import Process
import Quantity
import SeqDict exposing (SeqDict)
import SeqSet exposing (SeqSet)
import Set exposing (Set)
import Svg exposing (Svg)
import Svg.Attributes
import Task
import Test exposing (Test)
import Test.Html.Event
import Test.Html.Query
import Test.Html.Selector
import Test.Runner
import Time
import Url exposing (Url)
import Url.Parser
import Url.Parser.Query
import WebGLFix.Texture
import Websocket


{-| Configure the end to end test before starting it

    import Backend
    import Effect.Test
    import Frontend
    import Test exposing (Test)
    import Url

    config =
        { frontendApp = Frontend.appFunctions
        , backendApp = Backend.appFunctions
        , handleHttpRequest = always Effect.Test.UnhandledHttpRequest
        , handlePortToJs = always Nothing
        , handleFileUpload = always Effect.Test.UnhandledFileUpload
        , handleMultipleFilesUpload = always Effect.Test.UnhandledMultiFileUpload
        , domain = unsafeUrl "https://my-app.lamdera.app"
        }

    test : Test
    test =
        Effect.Test.start "myButton is clickable"
            |> Effect.Test.connectFrontend
                sessionId0
                myDomain
                { width = 1920, height = 1080 }
                (\( state, frontendActions ) ->
                    state
                        |> frontendActions.click { htmlId = "myButton" }
                )
            |> Effect.Test.toTest

    unsafeUrl : String -> Url
    unsafeUrl urlText =
        case Url.fromString urlText of
            Just url ->
                url

            Nothing ->
                unsafeUrl urlText

-}
type alias Config toBackend frontendMsg frontendModel toFrontend backendMsg backendModel =
    { frontendApp : FrontendApp toBackend frontendMsg frontendModel toFrontend
    , backendApp : BackendApp toBackend toFrontend backendMsg backendModel
    , handleHttpRequest : { data : Data frontendModel backendModel, currentRequest : HttpRequest } -> HttpResponse
    , handlePortToJs : { data : Data frontendModel backendModel, currentRequest : PortToJs } -> Maybe ( String, Json.Decode.Value )
    , handleFileUpload : { data : Data frontendModel backendModel, mimeTypes : List String } -> FileUpload
    , handleMultipleFilesUpload : { data : Data frontendModel backendModel, mimeTypes : List String } -> MultipleFilesUpload
    , domain : Url
    }


{-| Test config for a Browser.application app. See the examples folder for how to setup end-to-end tests for your app.
-}
configForApplication :
    { flags : flags
    , frontendApp :
        { init : flags -> Url.Url -> Effect.Browser.Navigation.Key -> ( frontendModel, Command FrontendOnly Never frontendMsg )
        , view : frontendModel -> Browser.Document frontendMsg
        , update : frontendMsg -> frontendModel -> ( frontendModel, Command FrontendOnly Never frontendMsg )
        , subscriptions : frontendModel -> Subscription FrontendOnly frontendMsg
        , onUrlRequest : UrlRequest -> frontendMsg
        , onUrlChange : Url.Url -> frontendMsg
        }
    , handleHttpRequest : { data : Data frontendModel (), currentRequest : HttpRequest } -> HttpResponse
    , handlePortToJs : { data : Data frontendModel (), currentRequest : PortToJs } -> Maybe ( String, Json.Decode.Value )
    , handleFileUpload : { data : Data frontendModel (), mimeTypes : List String } -> FileUpload
    , handleMultipleFilesUpload : { data : Data frontendModel (), mimeTypes : List String } -> MultipleFilesUpload
    , domain : Url
    }
    -> Config Never frontendMsg frontendModel Never Never ()
configForApplication data =
    { frontendApp =
        { init = data.frontendApp.init data.flags
        , update = data.frontendApp.update
        , updateFromBackend = \_ model -> ( model, Effect.Command.none )
        , view = data.frontendApp.view
        , subscriptions = data.frontendApp.subscriptions
        , onUrlRequest = data.frontendApp.onUrlRequest
        , onUrlChange = data.frontendApp.onUrlChange
        }
    , backendApp =
        { init = ( (), Effect.Command.none )
        , update = \_ model -> ( model, Effect.Command.none )
        , updateFromFrontend = \_ _ _ model -> ( model, Effect.Command.none )
        , subscriptions = \_ -> Effect.Subscription.none
        }
    , handleHttpRequest = data.handleHttpRequest
    , handlePortToJs = data.handlePortToJs
    , handleFileUpload = data.handleFileUpload
    , handleMultipleFilesUpload = data.handleMultipleFilesUpload
    , domain = data.domain
    }


{-| Test config for a Browser.document app. See the examples folder for how to setup end-to-end tests for your app.
-}
configForDocument :
    { flags : flags
    , noOpMsg : frontendMsg
    , frontendApp :
        { init : flags -> ( frontendModel, Command FrontendOnly Never frontendMsg )
        , view : frontendModel -> Browser.Document frontendMsg
        , update : frontendMsg -> frontendModel -> ( frontendModel, Command FrontendOnly Never frontendMsg )
        , subscriptions : frontendModel -> Subscription FrontendOnly frontendMsg
        }
    , handleHttpRequest : { data : Data frontendModel (), currentRequest : HttpRequest } -> HttpResponse
    , handlePortToJs : { data : Data frontendModel (), currentRequest : PortToJs } -> Maybe ( String, Json.Decode.Value )
    , handleFileUpload : { data : Data frontendModel (), mimeTypes : List String } -> FileUpload
    , handleMultipleFilesUpload : { data : Data frontendModel (), mimeTypes : List String } -> MultipleFilesUpload
    , domain : Url
    }
    -> Config Never frontendMsg frontendModel Never Never ()
configForDocument data =
    { frontendApp =
        { init = \_ _ -> data.frontendApp.init data.flags
        , update = data.frontendApp.update
        , updateFromBackend = \_ model -> ( model, Effect.Command.none )
        , view = data.frontendApp.view
        , subscriptions = data.frontendApp.subscriptions
        , onUrlRequest = \_ -> data.noOpMsg
        , onUrlChange = \_ -> data.noOpMsg
        }
    , backendApp =
        { init = ( (), Effect.Command.none )
        , update = \_ model -> ( model, Effect.Command.none )
        , updateFromFrontend = \_ _ _ model -> ( model, Effect.Command.none )
        , subscriptions = \_ -> Effect.Subscription.none
        }
    , handleHttpRequest = data.handleHttpRequest
    , handlePortToJs = data.handlePortToJs
    , handleFileUpload = data.handleFileUpload
    , handleMultipleFilesUpload = data.handleMultipleFilesUpload
    , domain = data.domain
    }


{-| Test config for a Browser.element app. See the examples folder for how to setup end-to-end tests for your app.
-}
configForElement :
    { flags : flags
    , noOpMsg : frontendMsg
    , frontendApp :
        { init : flags -> ( frontendModel, Command FrontendOnly Never frontendMsg )
        , view : frontendModel -> Html frontendMsg
        , update : frontendMsg -> frontendModel -> ( frontendModel, Command FrontendOnly Never frontendMsg )
        , subscriptions : frontendModel -> Subscription FrontendOnly frontendMsg
        }
    , handleHttpRequest : { data : Data frontendModel (), currentRequest : HttpRequest } -> HttpResponse
    , handlePortToJs : { data : Data frontendModel (), currentRequest : PortToJs } -> Maybe ( String, Json.Decode.Value )
    , handleFileUpload : { data : Data frontendModel (), mimeTypes : List String } -> FileUpload
    , handleMultipleFilesUpload : { data : Data frontendModel (), mimeTypes : List String } -> MultipleFilesUpload
    , domain : Url
    }
    -> Config Never frontendMsg frontendModel Never Never ()
configForElement data =
    { frontendApp =
        { init = \_ _ -> data.frontendApp.init data.flags
        , update = data.frontendApp.update
        , updateFromBackend = \_ model -> ( model, Effect.Command.none )
        , view = \model -> { title = "", body = [ data.frontendApp.view model ] }
        , subscriptions = data.frontendApp.subscriptions
        , onUrlRequest = \_ -> data.noOpMsg
        , onUrlChange = \_ -> data.noOpMsg
        }
    , backendApp =
        { init = ( (), Effect.Command.none )
        , update = \_ model -> ( model, Effect.Command.none )
        , updateFromFrontend = \_ _ _ model -> ( model, Effect.Command.none )
        , subscriptions = \_ -> Effect.Subscription.none
        }
    , handleHttpRequest = data.handleHttpRequest
    , handlePortToJs = data.handlePortToJs
    , handleFileUpload = data.handleFileUpload
    , handleMultipleFilesUpload = data.handleMultipleFilesUpload
    , domain = data.domain
    }


{-| Test config for a Browser.sandbox app. See the examples folder for how to setup end-to-end tests for your app.
-}
configForSandbox :
    { noOpMsg : frontendMsg
    , frontendApp :
        { init : frontendModel
        , view : frontendModel -> Html frontendMsg
        , update : frontendMsg -> frontendModel -> frontendModel
        }
    , handleHttpRequest : { data : Data frontendModel (), currentRequest : HttpRequest } -> HttpResponse
    , handlePortToJs : { data : Data frontendModel (), currentRequest : PortToJs } -> Maybe ( String, Json.Decode.Value )
    , handleFileUpload : { data : Data frontendModel (), mimeTypes : List String } -> FileUpload
    , handleMultipleFilesUpload : { data : Data frontendModel (), mimeTypes : List String } -> MultipleFilesUpload
    , domain : Url
    }
    -> Config Never frontendMsg frontendModel Never Never ()
configForSandbox data =
    { frontendApp =
        { init = \_ _ -> ( data.frontendApp.init, Effect.Command.none )
        , update = \msg model -> ( data.frontendApp.update msg model, Effect.Command.none )
        , updateFromBackend = \_ model -> ( model, Effect.Command.none )
        , view = \model -> { title = "", body = [ data.frontendApp.view model ] }
        , subscriptions = \_ -> Effect.Subscription.none
        , onUrlRequest = \_ -> data.noOpMsg
        , onUrlChange = \_ -> data.noOpMsg
        }
    , backendApp =
        { init = ( (), Effect.Command.none )
        , update = \_ model -> ( model, Effect.Command.none )
        , updateFromFrontend = \_ _ _ model -> ( model, Effect.Command.none )
        , subscriptions = \_ -> Effect.Subscription.none
        }
    , handleHttpRequest = data.handleHttpRequest
    , handlePortToJs = data.handlePortToJs
    , handleFileUpload = data.handleFileUpload
    , handleMultipleFilesUpload = data.handleMultipleFilesUpload
    , domain = data.domain
    }


{-| Possible simulated user actions for when `Effect.File.Select.file` is triggered.
-}
type FileUpload
    = UploadFile FileData
    | UnhandledFileUpload


{-| File data for when simulating a user uploading a file via `Effect.File.Select.file` or `Effect.File.Select.files`
-}
type FileData
    = FileUploadData { name : String, mimeType : String, content : Effect.Internal.FileUploadContent, lastModified : Time.Posix }


{-| Create a file upload containing text data
-}
uploadStringFile : String -> String -> String -> Time.Posix -> FileData
uploadStringFile name mimeType content lastModified =
    FileUploadData
        { name = name
        , mimeType = mimeType
        , content = Effect.Internal.StringFile content
        , lastModified = lastModified
        }


{-| Create a file upload containing binary data
-}
uploadBytesFile : String -> String -> Bytes -> Time.Posix -> FileData
uploadBytesFile name mimeType content lastModified =
    FileUploadData
        { name = name
        , mimeType = mimeType
        , content = Effect.Internal.BytesFile content
        , lastModified = lastModified
        }


{-| Possible simulated user actions for when `Effect.File.Select.files` is triggered.
-}
type MultipleFilesUpload
    = UploadMultipleFiles FileData (List FileData)
    | UnhandledMultiFileUpload


{-| -}
type alias ToBackendData toBackend =
    { sessionId : SessionId
    , clientId : ClientId
    , toBackend : toBackend
    , stepIndex : Int
    }


{-| -}
type alias BackendPendingEffect toFrontend backendMsg =
    { cmds : List (FlattenedCommand BackendOnly toFrontend backendMsg)
    , createdAt : Time.Posix
    , stepIndex : Int
    }


{-| -}
type alias FrontendPendingEffect toBackend frontendMsg =
    { cmds : List (FlattenedCommand FrontendOnly toBackend frontendMsg)
    , createdAt : Time.Posix
    , stepIndex : Int
    }


{-| -}
type alias State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel =
    { testName : String
    , frontendApp : FrontendApp toBackend frontendMsg frontendModel toFrontend
    , backendApp : BackendApp toBackend toFrontend backendMsg backendModel
    , model : backendModel
    , history : Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    , pendingEffects : Array (BackendPendingEffect toFrontend backendMsg)
    , frontends : SeqDict ClientId (FrontendState toBackend frontendMsg frontendModel toFrontend)
    , counter : Int
    , elapsedTime : Duration
    , startTime : Time.Posix
    , toBackend : List (ToBackendData toBackend)
    , timers : SeqDict Duration { startTime : Time.Posix }
    , testErrors : List TestError
    , httpRequests : List HttpRequest
    , websockets : SeqDict Websocket.Connection WebsocketState
    , fileUploads : List { uploadedAt : Time.Posix, uploadedBy : ClientId, upload : FileUpload }
    , multipleFileUploads : List { uploadedAt : Time.Posix, uploadedBy : ClientId, upload : MultipleFilesUpload }
    , handleHttpRequest : { data : Data frontendModel backendModel, currentRequest : HttpRequest } -> HttpResponse
    , handlePortToJs :
        { currentRequest : PortToJs, data : Data frontendModel backendModel }
        -> Maybe ( String, Json.Decode.Value )
    , portRequests : List PortToJs
    , portBytesRequests : List PortToJsBytes
    , handleFileUpload : { data : Data frontendModel backendModel, mimeTypes : List String } -> FileUpload
    , handleMultipleFilesUpload : { data : Data frontendModel backendModel, mimeTypes : List String } -> MultipleFilesUpload
    , domain : Url
    , snapshots : List { name : String, body : List (Html frontendMsg), width : Int, height : Int }
    , downloads : List { filename : String, mimeType : String, content : FileContents, downloadedAt : Time.Posix }
    }


{-| -}
type alias WebsocketState =
    { createdAt : Time.Posix, closedAt : Maybe Time.Posix, dataSent : Array { data : String, sentAt : Time.Posix } }


{-| -}
type alias Data frontendModel backendModel =
    { httpRequests : List HttpRequest
    , websockets : SeqDict ( RequestedBy, Effect.Websocket.Connection ) WebsocketState
    , portRequests : List PortToJs
    , portBytesRequests : List PortToJsBytes
    , fileUploads : List { uploadedAt : Time.Posix, uploadedBy : ClientId, upload : FileUpload }
    , multipleFileUploads : List { uploadedAt : Time.Posix, uploadedBy : ClientId, upload : MultipleFilesUpload }
    , time : Time.Posix
    , backend : backendModel
    , frontends : SeqDict ClientId frontendModel
    , downloads : List { filename : String, mimeType : String, content : FileContents, downloadedAt : Time.Posix }
    }


{-| -}
stateToData : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Data frontendModel backendModel
stateToData state =
    { httpRequests = state.httpRequests
    , websockets =
        List.foldl
            (\( clientId, frontend ) list ->
                List.map
                    (\( key, value ) -> ( ( RequestedByFrontend clientId, Effect.Websocket.internalToConnection key ), value ))
                    (SeqDict.toList frontend.websockets)
                    ++ list
            )
            (List.map
                (\( key, value ) -> ( ( RequestedByBackend, Effect.Websocket.internalToConnection key ), value ))
                (SeqDict.toList state.websockets)
            )
            (SeqDict.toList state.frontends)
            |> SeqDict.fromList
    , portRequests = state.portRequests
    , portBytesRequests = state.portBytesRequests
    , fileUploads = state.fileUploads
    , multipleFileUploads = state.multipleFileUploads
    , time = currentTime state
    , backend = state.model
    , frontends = SeqDict.map (\_ frontend -> frontend.model) state.frontends
    , downloads = state.downloads
    }


{-| -}
type FileContents
    = StringFile String
    | BytesFile Bytes


{-| -}
type alias PortToJs =
    { clientId : ClientId, portName : String, value : Json.Encode.Value }


{-| What a client sent over a port that carries `Bytes` rather than JSON.
-}
type alias PortToJsBytes =
    { clientId : ClientId, portName : String, value : Bytes }


{-| -}
type alias HttpRequest =
    { requestedBy : RequestedBy
    , method : String
    , url : String
    , body : HttpBody
    , headers : List ( String, String )
    , sentAt : Time.Posix
    , tracker : Maybe String
    }


{-| The response for an http request.
Note that if the http request was expecting one form of data (for example json) and the response contains a different type of data (for example a String) then the data will automatically be converted.
The exception to this is Texture. If the request is expecting a Texture (this will only happen with `Effect.WebGL.Texture.load` and `Effect.WebGL.Texture.loadWith`) then the response has to contain a Texture if you want the request to succeed.
In other words, sending the Bytes that represent that texture won't work.
-}
type HttpResponse
    = BadUrlResponse String
    | TimeoutResponse
    | NetworkErrorResponse
    | BadStatusResponse Effect.Http.Metadata String
    | BytesHttpResponse Effect.Http.Metadata Bytes
    | StringHttpResponse Effect.Http.Metadata String
    | JsonHttpResponse Effect.Http.Metadata Json.Encode.Value
    | TextureHttpResponse Effect.Http.Metadata Effect.WebGL.Texture.Texture
    | UnhandledHttpRequest


{-| Who made this http request?
-}
type RequestedBy
    = RequestedByFrontend ClientId
    | RequestedByBackend


{-| Only use this for tests!
-}
fakeNavigationKey : Effect.Browser.Navigation.Key
fakeNavigationKey =
    Effect.Browser.Navigation.fromInternalKey Effect.Internal.MockNavigationKey


{-| -}
httpBodyFromInternal : Effect.Internal.HttpBody -> HttpBody
httpBodyFromInternal body =
    case body of
        Effect.Internal.EmptyBody ->
            EmptyBody

        Effect.Internal.StringBody record ->
            StringBody record

        Effect.Internal.JsonBody value ->
            JsonBody value

        Effect.Internal.MultipartBody httpParts ->
            List.map httpPartFromInternal httpParts |> MultipartBody

        Effect.Internal.BytesBody string bytes ->
            BytesBody string bytes

        Effect.Internal.FileBody file ->
            FileBody file


{-| -}
type HttpBody
    = EmptyBody
    | StringBody { contentType : String, content : String }
    | JsonBody Json.Encode.Value
    | MultipartBody (List HttpPart)
    | BytesBody String Bytes
    | FileBody File


{-| -}
httpPartFromInternal : Effect.Internal.HttpPart -> HttpPart
httpPartFromInternal part =
    case part of
        Effect.Internal.StringPart a b ->
            StringPart a b

        Effect.Internal.FilePart string file ->
            FilePart string file

        Effect.Internal.BytesPart key mimeType bytes ->
            BytesPart { key = key, mimeType = mimeType, content = bytes }


{-| -}
type TestError
    = CustomError String
    | UserEventError HtmlId String
    | ClientIdNotFound ClientId
    | ViewTestError String
    | InvalidLinkUrl String
    | InvalidFrontendConnectUrl String
    | InvalidBrowserNavigationUrl String
    | FileUploadNotHandled
    | MultipleFilesUploadNotHandled
    | HttpResponseContainsBytesThatCantConvertToString HttpRequest
    | HttpResponseCantConvertTextureToString HttpRequest
    | HttpRequestNotHandled HttpRequest
    | PortEventNotHandled String
    | WebsocketClosed
    | WebsocketMissing


{-| -}
type HttpPart
    = StringPart String String
    | FilePart String File
    | BytesPart { key : String, mimeType : String, content : Bytes }


{-| -}
type EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    = EndToEndTest (EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    | EndToEndTestGroup String (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))


{-| Group together multiple end to end tests so they are easier to find.

    import Effect.Test

    Effect.Test.testGroup
        "Login tests"
        [ Effect.Test.start "Login via homepage" ...
        , Effect.Test.start "Login via promotional link" ...
        ]

-}
testGroup : String -> List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) -> EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
testGroup =
    EndToEndTestGroup


{-| -}
type EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    = NextStep (State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) (EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    | AndThen (State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) (EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    | Start (State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)


{-| -}
type Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    = Action
        (EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
         -> EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        )


{-| Make the test fail if it doesn't seem some condition.
-}
checkState :
    DelayInMs
    -> (Data frontendModel backendModel -> Result String ())
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
checkState delay checkFunc =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case checkFunc (stateToData state) of
                            Ok () ->
                                addEvent (CheckStateEvent { checkType = CheckState }) Nothing state

                            Err error ->
                                addEvent
                                    (CheckStateEvent { checkType = CheckState })
                                    (Just (CustomError error))
                                    state
                    )
        )


{-| Make the test fail if the backend model doesn't seem some condition.
-}
checkBackend :
    DelayInMs
    -> (backendModel -> Result String ())
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
checkBackend delay checkFunc =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case checkFunc state.model of
                            Ok () ->
                                addEvent (CheckStateEvent { checkType = CheckBackend }) Nothing state

                            Err error ->
                                addEvent
                                    (CheckStateEvent { checkType = CheckBackend })
                                    (Just (CustomError error))
                                    state
                    )
        )


{-| -}
checkFrontend :
    ClientId
    -> DelayInMs
    -> (frontendModel -> Result String ())
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
checkFrontend clientId delay checkFunc =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                case checkFunc frontend.model of
                                    Ok () ->
                                        addEvent
                                            (CheckStateEvent { checkType = CheckFrontendState clientId })
                                            Nothing
                                            state

                                    Err error ->
                                        addEvent
                                            (CheckStateEvent { checkType = CheckFrontendState clientId })
                                            (Just (CustomError error))
                                            state

                            Nothing ->
                                addEvent
                                    (CheckStateEvent { checkType = CheckFrontendState clientId })
                                    (Just (ClientIdNotFound clientId))
                                    state
                    )
        )


{-| -}
checkView :
    ClientId
    -> DelayInMs
    -> (Test.Html.Query.Single frontendMsg -> Expectation)
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
checkView clientId delay query =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                let
                                    checkType : CheckType
                                    checkType =
                                        CheckFrontendView clientId (\() -> describeQuery query)
                                in
                                case
                                    state.frontendApp.view frontend.model
                                        |> .body
                                        |> Html.div []
                                        |> Test.Html.Query.fromHtml
                                        |> query
                                        |> Test.Runner.getFailureReason
                                of
                                    Just { description } ->
                                        addEvent
                                            (CheckStateEvent { checkType = checkType })
                                            ((case String.split "▼ " description |> List.reverse |> List.head of
                                                Just error ->
                                                    "The following view check failed: " ++ error

                                                Nothing ->
                                                    ""
                                             )
                                                |> ViewTestError
                                                |> Just
                                            )
                                            state

                                    Nothing ->
                                        addEvent
                                            (CheckStateEvent { checkType = checkType })
                                            Nothing
                                            state

                            Nothing ->
                                addEvent
                                    (CheckStateEvent { checkType = CheckFrontendView clientId (\() -> describeQuery query) })
                                    (Just (ClientIdNotFound clientId))
                                    state
                    )
        )


{-| What a view check is looking for. A query can't be inspected, but it does say what's missing when it fails, so we run it on an empty page.

Queries that pass on an empty page (`Query.hasNot` for example) can't be described this way.

-}
describeQuery : (Test.Html.Query.Single frontendMsg -> Expectation) -> Maybe String
describeQuery query =
    Html.div [] []
        |> Test.Html.Query.fromHtml
        |> query
        |> Test.Runner.getFailureReason
        |> Maybe.andThen
            (\{ description } ->
                case String.split "✗ " description |> List.drop 1 |> List.reverse |> List.head of
                    Just reason ->
                        if String.startsWith "Query." reason then
                            -- It got stuck looking for the element to check, so say which element that is
                            String.split "▼ Query." description
                                |> List.reverse
                                |> List.head
                                |> Maybe.andThen (String.lines >> List.head)

                        else
                            Just reason

                    Nothing ->
                        Nothing
            )
        |> Maybe.map (String.words >> List.filter ((/=) "") >> String.join " ")


{-| -}
frontendUpdate :
    ClientId
    -> DelayInMs
    -> frontendMsg
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
frontendUpdate clientId delay msg =
    Action
        (\instructions ->
            let
                event : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                event =
                    TestEvent (Just clientId) ("Trigger frontend update: " ++ Debug.toString msg)
            in
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        if SeqDict.member clientId state.frontends then
                            addEvent event Nothing state |> handleFrontendUpdate clientId (currentTime state) msg

                        else
                            addEvent event (Just (ClientIdNotFound clientId)) state
                    )
        )


{-| -}
testErrorToString : TestError -> String
testErrorToString error =
    case error of
        CustomError text_ ->
            text_

        UserEventError htmlId text_ ->
            "User input event for \"" ++ Effect.Browser.Dom.idToString htmlId ++ "\" failed. " ++ text_

        ClientIdNotFound clientId ->
            "Client Id " ++ Effect.Lamdera.clientIdToString clientId ++ " not found"

        ViewTestError string ->
            string

        InvalidLinkUrl url ->
            url ++ " is not an absolute path. Make sure it looks like \"/\" or \"/homepage\" and not \"https://domain.com/homepage\" or \"homepage\"."

        InvalidFrontendConnectUrl url ->
            url ++ " is not an absolute path. Make sure it looks like \"/\" or \"/homepage\" and not \"https://domain.com/homepage\" or \"homepage\"."

        InvalidBrowserNavigationUrl url ->
            url ++ " is not an absolute path. Make sure it looks like \"/\" or \"/homepage\" and not \"https://domain.com/homepage\" or \"homepage\"."

        FileUploadNotHandled ->
            "A client tried uploading a file but it wasn't handled by Config.handleFileUpload"

        MultipleFilesUploadNotHandled ->
            "A client tried uploading multiple files but it wasn't handled by Config.multipleFilesUpload"

        HttpResponseContainsBytesThatCantConvertToString httpRequest ->
            "Config.handleHttpRequest returned Bytes to " ++ httpRequest.url ++ " but a String was expected and the Bytes couldn't be converted into a valid UTF-8 string"

        HttpResponseCantConvertTextureToString httpRequest ->
            "Config.handleHttpRequest returned a Texture to " ++ httpRequest.url ++ " but a String was expected"

        HttpRequestNotHandled httpRequest ->
            "A client tried making an http request to " ++ httpRequest.url ++ " but it wasn't handled by Config.handleHttpRequest"

        PortEventNotHandled portName ->
            "Data was sent to the frontend through a port named \"" ++ portName ++ "\" but there was no subscription for it"

        WebsocketClosed ->
            "websocketSendString was called on a websocket that is already closed."

        WebsocketMissing ->
            "websocketSendString was called on a websocket that doesn't exist."


{-| -}
toTest : EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Test
toTest endToEndTestGroup =
    case endToEndTestGroup of
        EndToEndTestGroup name group2 ->
            Test.describe name (List.map toTest group2)

        EndToEndTest instructions ->
            Test.test (getTestName instructions)
                (\() ->
                    let
                        state =
                            instructionsToState instructions
                    in
                    case state.testErrors of
                        firstError :: _ ->
                            firstErrorToString firstError state |> Expect.fail

                        [] ->
                            let
                                duplicates =
                                    gatherEqualsBy .name state.snapshots
                                        |> List.filterMap
                                            (\( first, rest ) ->
                                                if List.isEmpty rest then
                                                    Nothing

                                                else
                                                    Just ( first.name, List.length rest + 1 )
                                            )
                            in
                            case duplicates of
                                [] ->
                                    Expect.pass

                                ( name, count ) :: [] ->
                                    "A snapshot named \""
                                        ++ name
                                        ++ "\" appears "
                                        ++ String.fromInt count
                                        ++ " times. Make sure snapshot names are unique!"
                                        |> Expect.fail

                                rest ->
                                    "These snapshot names appear multiple times:"
                                        ++ String.concat
                                            (List.map
                                                (\( name, count ) -> "\n" ++ name ++ " (" ++ String.fromInt count ++ " times)")
                                                rest
                                            )
                                        ++ " Make sure snapshot names are unique!"
                                        |> Expect.fail
                )


{-| Copied from elm-community/list-extra

Group equal elements together. A function is applied to each element of the list
and then the equality check is performed against the results of that function evaluation.
Elements will be grouped in the same order as they appear in the original list. The
same applies to elements within each group.
gatherEqualsBy .age [{age=25},{age=23},{age=25}]
--> [({age=25},[{age=25}]),({age=23},[])]

-}
gatherEqualsBy : (a -> b) -> List a -> List ( a, List a )
gatherEqualsBy extract list =
    gatherWith (\a b -> extract a == extract b) list


{-| Copied from elm-community/list-extra

Group equal elements together using a custom equality function. Elements will be
grouped in the same order as they appear in the original list. The same applies to
elements within each group.
gatherWith (==) [1,2,1,3,2]
--> [(1,[1]),(2,[2]),(3,[])]

-}
gatherWith : (a -> a -> Bool) -> List a -> List ( a, List a )
gatherWith testFn list =
    let
        helper : List a -> List ( a, List a ) -> List ( a, List a )
        helper scattered gathered =
            case scattered of
                [] ->
                    List.reverse gathered

                toGather :: population ->
                    let
                        ( gathering, remaining ) =
                            List.partition (testFn toGather) population
                    in
                    helper remaining (( toGather, gathering ) :: gathered)
    in
    helper list []


{-| Get all snapshots from a test.
This can be used with Effect.Snapshot.uploadSnapshots to perform visual regression testing.
-}
toSnapshots :
    EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List (Snapshot frontendMsg)
toSnapshots endToEndTestGroup =
    toSnapshotsHelper "" endToEndTestGroup


{-| Get all snapshots from a test.
This can be used with Effect.Snapshot.uploadSnapshots to perform visual regression testing.
-}
toSnapshotsHelper :
    String
    -> EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List (Snapshot frontendMsg)
toSnapshotsHelper path endToEndTestGroup =
    case endToEndTestGroup of
        EndToEndTestGroup name group2 ->
            List.concatMap (toSnapshotsHelper (path ++ name ++ "/")) group2

        EndToEndTest instructions ->
            let
                state =
                    instructionsToState instructions
            in
            List.map
                (\{ name, body, width, height } ->
                    { name = path ++ state.testName ++ ": " ++ name
                    , body = body
                    , widths = List.Nonempty.fromElement width
                    , minimumHeight = Just height
                    }
                )
                state.snapshots


{-| Everything that happened in a test, as plain data. Useful if you want to build your own way of looking at a test.

`name` includes the names of the groups the test is in.

-}
type alias Timeline frontendModel backendModel =
    { name : String
    , steps : List (TimelineStep frontendModel backendModel)
    }


{-| One step of a test, and what every client and the backend looked like right after it.

  - `label` describes what happened, for example `Click "start-game" button`
  - `by` is the client it happened to, or `Nothing` if it happened on the backend
  - `groups` are the names of the `collapsableGroup`s the step is in, outermost first
  - `errors` are the checks that failed in this step
  - `isMain` is true for the steps you'd mention if you were to retell the test: what the test did, what changed by itself when time passed, and what failed. Everything else, such as the messages sent as a result, follows from the main step before it.

-}
type alias TimelineStep frontendModel backendModel =
    { label : String
    , by : Maybe ClientId
    , time : Time.Posix
    , groups : List String
    , frontends : List (TimelineFrontend frontendModel)
    , backend : backendModel
    , errors : List String
    , isMain : Bool
    }


{-| A connected client. They're listed in the order they connected.
-}
type alias TimelineFrontend frontendModel =
    { clientId : ClientId
    , sessionId : SessionId
    , model : frontendModel
    , url : Url
    , windowSize : { width : Int, height : Int }
    }


{-| Run a test (or a group of them) and get every step it went through, with the state of every client and the backend at each step.

    import Effect.Test

    Effect.Test.toTimeline myTest
        |> List.concatMap .steps
        |> List.filter (\step -> List.member "Checkout" step.groups)

-}
toTimeline :
    EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List (Timeline frontendModel backendModel)
toTimeline test =
    toTimelineHelper "" test


toTimelineHelper :
    String
    -> EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List (Timeline frontendModel backendModel)
toTimelineHelper path endToEndTest =
    case endToEndTest of
        EndToEndTestGroup name tests ->
            List.concatMap (toTimelineHelper (path ++ name ++ "/")) tests

        EndToEndTest instructions ->
            let
                state : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                state =
                    instructionsToState instructions

                mainSteps : Set Int
                mainSteps =
                    mainStepIndexes state.history |> Set.fromList
            in
            [ { name = path ++ state.testName
              , steps =
                    Array.foldl
                        (\event ( index, openGroups, steps ) ->
                            let
                                step : List String -> TimelineStep frontendModel backendModel
                                step groups =
                                    eventToTimelineStep (Set.member index mainSteps) groups event
                            in
                            case event.eventType of
                                CollapsableGroupStart name _ ->
                                    ( index + 1, name :: openGroups, step (name :: openGroups) :: steps )

                                CollapsableGroupEnd _ ->
                                    ( index + 1, List.drop 1 openGroups, step openGroups :: steps )

                                _ ->
                                    ( index + 1, openGroups, step openGroups :: steps )
                        )
                        ( 0, [], [] )
                        state.history
                        |> (\( _, _, steps ) -> steps)
                        |> List.reverse
              }
            ]


eventToTimelineStep :
    Bool
    -> List String
    -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> TimelineStep frontendModel backendModel
eventToTimelineStep isMain openGroups event =
    { label = eventLabel event.eventType
    , by =
        case eventTypeToTimelineType event.eventType of
            FrontendTimeline clientId ->
                Just clientId

            BackendTimeline ->
                Nothing
    , time = event.time
    , groups = List.reverse openGroups
    , frontends =
        SeqDict.toList event.frontends
            |> List.map
                (\( clientId, frontend ) ->
                    { clientId = clientId
                    , sessionId = frontend.sessionId
                    , model = frontend.model
                    , url = frontend.url
                    , windowSize = frontend.windowSize
                    }
                )
    , backend = event.backend
    , errors = List.map testErrorToString event.testErrors
    , isMain = isMain
    }


{-| Which steps are worth stopping at. In order:

  - The first step, clients connecting, and everything the test itself did
  - Timers that made something happen: the backend changed, or a client sent it a message
  - Anything that failed

Two kinds of repetition are left out: typing or moving the pointer over the same element again keeps only the last one, and checks that directly follow another check are part of the first one.

-}
mainStepIndexes : Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) -> List Int
mainStepIndexes steps =
    Array.foldl
        (\event state ->
            let
                add : List ( Int, Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel ) -> List ( Int, Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
                add list =
                    ( state.index, event ) :: list

                previousMain : Maybe (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
                previousMain =
                    List.head state.main |> Maybe.map Tuple.second

                isSoonAfter : Time.Posix -> Bool
                isSoonAfter time =
                    Time.posixToMillis event.time - Time.posixToMillis time <= 1000
            in
            { index = state.index + 1
            , backend = Just event.backend
            , lastCheck =
                case event.eventType of
                    CheckStateEvent _ ->
                        event.time

                    _ ->
                        state.lastCheck
            , main =
                if not (List.isEmpty event.testErrors) || state.index == 0 then
                    add state.main

                else
                    case ( event.eventType, previousMain ) of
                        ( CheckStateEvent _, Just previous ) ->
                            case previous.eventType of
                                CheckStateEvent _ ->
                                    if List.isEmpty previous.testErrors && isSoonAfter state.lastCheck then
                                        state.main

                                    else
                                        add state.main

                                _ ->
                                    add state.main

                        ( UserInputEvent input2, Just previous ) ->
                            case previous.eventType of
                                UserInputEvent previousInput ->
                                    if List.isEmpty previous.testErrors && isRepeatedInput previousInput input2 then
                                        List.drop 1 state.main |> add

                                    else
                                        add state.main

                                _ ->
                                    add state.main

                        ( BackendUpdateEvent _ _, _ ) ->
                            if
                                event.isFromTimer
                                    && (state.backend /= Just event.backend)
                                    && not
                                        (case previousMain of
                                            Just previous ->
                                                previous.isFromTimer && isSoonAfter previous.time

                                            Nothing ->
                                                False
                                        )
                            then
                                add state.main

                            else
                                state.main

                        ( FrontendUpdateEvent clientId _ cmds, _ ) ->
                            if
                                event.isFromTimer
                                    && hasToBackendCmds cmds
                                    && not
                                        (case previousMain of
                                            Just previous ->
                                                previous.isFromTimer && (eventTypeToTimelineType previous.eventType == FrontendTimeline clientId)

                                            Nothing ->
                                                False
                                        )
                            then
                                add state.main

                            else
                                state.main

                        ( FrontendInitEvent _, _ ) ->
                            add state.main

                        _ ->
                            if isSkippable event.eventType then
                                add state.main

                            else
                                state.main
            }
        )
        { index = 0, main = [], lastCheck = Time.millisToPosix 0, backend = Nothing }
        steps
        |> .main
        |> List.map Tuple.first
        |> List.reverse


{-| Typing more into the same input, or moving over the same element.
-}
isRepeatedInput : { clientId : ClientId, inputType : UserInputType } -> { clientId : ClientId, inputType : UserInputType } -> Bool
isRepeatedInput previous next =
    (previous.clientId == next.clientId)
        && (case ( previous.inputType, next.inputType ) of
                ( UserInputsText a _, UserInputsText b _ ) ->
                    a == b

                ( UserPointerMoveEvent a _, UserPointerMoveEvent b _ ) ->
                    a == b

                ( UserMouseMoveEvent a _, UserMouseMoveEvent b _ ) ->
                    a == b

                ( UserTouchMoveEvent a _, UserTouchMoveEvent b _ ) ->
                    a == b

                ( UserWheelEvent a, UserWheelEvent b ) ->
                    a == b

                _ ->
                    False
           )


{-| Everything between two main steps folds into the first of them, the same way a collapsed group folds into its start.
-}
mainStepRanges : Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) -> List CollapsableRange
mainStepRanges steps =
    let
        indexes : List Int
        indexes =
            mainStepIndexes steps
    in
    List.map2
        (\from next -> { name = "", startIndex = from, endIndex = next - 1 })
        indexes
        (List.drop 1 indexes ++ [ Array.length steps ])
        |> List.filter (\range -> range.startIndex < range.endIndex)


{-| -}
instructionsToState :
    EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
instructionsToState inProgress =
    case inProgress of
        NextStep stateFunc inProgress_ ->
            instructionsToState inProgress_ |> stateFunc

        AndThen stateFunc inProgress_ ->
            instructionsToState inProgress_ |> stateFunc |> instructionsToState

        Start state ->
            state


{-| -}
type alias FrontendState toBackend frontendMsg frontendModel toFrontend =
    { model : frontendModel
    , sessionId : SessionId
    , pendingEffects : Array (FrontendPendingEffect toBackend frontendMsg)
    , toFrontend : List (ToFrontendData toFrontend)
    , timers : SeqDict Duration { startTime : Time.Posix }
    , navigation : NavigationHistory
    , windowSize : { width : Int, height : Int }
    , toBackendLatency : Duration
    , toFrontendLatency : Duration
    , websockets : SeqDict Websocket.Connection WebsocketState
    }


{-| -}
type alias FrontendApp toBackend frontendMsg frontendModel toFrontend =
    { init : Url -> Effect.Browser.Navigation.Key -> ( frontendModel, Command FrontendOnly toBackend frontendMsg )
    , onUrlRequest : UrlRequest -> frontendMsg
    , onUrlChange : Url -> frontendMsg
    , update : frontendMsg -> frontendModel -> ( frontendModel, Command FrontendOnly toBackend frontendMsg )
    , updateFromBackend : toFrontend -> frontendModel -> ( frontendModel, Command FrontendOnly toBackend frontendMsg )
    , view : frontendModel -> Browser.Document frontendMsg
    , subscriptions : frontendModel -> Subscription FrontendOnly frontendMsg
    }


{-| -}
type alias BackendApp toBackend toFrontend backendMsg backendModel =
    { init : ( backendModel, Command BackendOnly toFrontend backendMsg )
    , update : backendMsg -> backendModel -> ( backendModel, Command BackendOnly toFrontend backendMsg )
    , updateFromFrontend : SessionId -> ClientId -> toBackend -> backendModel -> ( backendModel, Command BackendOnly toFrontend backendMsg )
    , subscriptions : backendModel -> Subscription BackendOnly backendMsg
    }


{-| How many milliseconds to delay something by
-}
type alias DelayInMs =
    Float


{-| FrontendActions contains the possible functions we can call on the client we just connected.

    import Effect.Test
    import Test exposing (Test)
    import Url

    config =
        { frontendApp = Frontend.appFunctions
        , backendApp = Backend.appFunctions
        , handleHttpRequest = always Effect.Test.UnhandledHttpRequest
        , handlePortToJs = always Nothing
        , handleFileUpload = always Effect.Test.UnhandledFileUpload
        , handleMultipleFilesUpload = always Effect.Test.UnhandledMultiFileUpload
        , domain = unsafeUrl "https://my-app.lamdera.app"
        }

    test : Test
    test =
        Effect.Test.start "myButton is clickable"
            |> Effect.Test.connectFrontend
                sessionId0
                myDomain
                { width = 1920, height = 1080 }
                (\( state, frontendActions ) ->
                    -- frontendActions is a record we can use on this specific frontend we just connected
                    state
                        |> frontendActions.click { htmlId = "myButton" }
                )
            |> Effect.Test.toTest

    unsafeUrl : String -> Url
    unsafeUrl urlText =
        case Url.fromString urlText of
            Just url ->
                url

            Nothing ->
                unsafeUrl urlText

-}
type alias FrontendActions toBackend frontendMsg frontendModel toFrontend backendMsg backendModel =
    { clientId : ClientId
    , keyDown :
        DelayInMs
        -> HtmlId
        -> KeyEvent
        -> List KeyOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , keyUp :
        DelayInMs
        -> HtmlId
        -> KeyEvent
        -> List KeyOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , pointerDown :
        DelayInMs
        -> HtmlId
        -> PointerEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , pointerUp :
        DelayInMs
        -> HtmlId
        -> PointerEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , pointerEnter :
        DelayInMs
        -> HtmlId
        -> PointerEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , pointerOut :
        DelayInMs
        -> HtmlId
        -> PointerEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , pointerCancel :
        DelayInMs
        -> HtmlId
        -> PointerEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , pointerMove :
        DelayInMs
        -> HtmlId
        -> PointerEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , pointerLeave :
        DelayInMs
        -> HtmlId
        -> PointerEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , pointerOver :
        DelayInMs
        -> HtmlId
        -> PointerEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , touchStart :
        DelayInMs
        -> HtmlId
        -> TouchEvent
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , touchMove :
        DelayInMs
        -> HtmlId
        -> TouchEvent
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , touchEnd :
        DelayInMs
        -> HtmlId
        -> TouchEvent
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , touchCancel :
        DelayInMs
        -> HtmlId
        -> TouchEvent
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , mouseDown :
        DelayInMs
        -> HtmlId
        -> MouseEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , mouseUp :
        DelayInMs
        -> HtmlId
        -> MouseEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , mouseEnter :
        DelayInMs
        -> HtmlId
        -> MouseEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , mouseOut :
        DelayInMs
        -> HtmlId
        -> MouseEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , mouseMove :
        DelayInMs
        -> HtmlId
        -> MouseEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , mouseLeave :
        DelayInMs
        -> HtmlId
        -> MouseEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , mouseOver :
        DelayInMs
        -> HtmlId
        -> MouseEvent
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , wheel :
        DelayInMs
        -> HtmlId
        -> Float
        -> ( Float, Float )
        -> List WheelOptions
        -> List PointerOptions
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , focus :
        DelayInMs
        -> HtmlId
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , blur :
        DelayInMs
        -> HtmlId
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , click :
        DelayInMs
        -> HtmlId
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , input :
        DelayInMs
        -> HtmlId
        -> String
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , clickLink :
        DelayInMs
        -> String
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , resizeWindow :
        DelayInMs
        -> { width : Int, height : Int }
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , checkView :
        DelayInMs
        -> (Test.Html.Query.Single frontendMsg -> Expectation)
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , update :
        DelayInMs
        -> frontendMsg
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , sendToBackend :
        DelayInMs
        -> toBackend
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , snapshotView :
        DelayInMs
        -> { name : String }
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , checkModel :
        DelayInMs
        -> (frontendModel -> Result String ())
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , custom :
        DelayInMs
        -> HtmlId
        -> String
        -> Json.Encode.Value
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , portEvent :
        DelayInMs
        -> String
        -> Json.Encode.Value
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , portEventBytes :
        DelayInMs
        -> String
        -> Bytes
        -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , navigateBack : DelayInMs -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , navigateForward : DelayInMs -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , setNetworkLatency : DelayInMs -> Latency -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , websocketSendString : DelayInMs -> Effect.Websocket.Connection -> String -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , websocketClose : DelayInMs -> Effect.Websocket.Connection -> Effect.Websocket.CloseEventCode -> String -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    }


{-| Send data to a websocket listener on the backend.
-}
websocketSendString : DelayInMs -> Effect.Websocket.Connection -> String -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
websocketSendString delay connection data =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        let
                            connection2 : Websocket.Connection
                            connection2 =
                                Effect.Websocket.connectionToInternal connection
                        in
                        case SeqDict.get connection2 state.websockets of
                            Just websocket ->
                                List.foldl
                                    (\msg state2 ->
                                        handleBackendUpdate (currentTime state2) (msg data) state2
                                    )
                                    (addEvent
                                        (WebsocketSendStringEvent Nothing connection2 data)
                                        (case websocket.closedAt of
                                            Just _ ->
                                                Just WebsocketClosed

                                            Nothing ->
                                                Nothing
                                        )
                                        { state
                                            | websockets =
                                                SeqDict.insert
                                                    connection2
                                                    { websocket
                                                        | dataSent =
                                                            Array.push
                                                                { sentAt = currentTime state, data = data }
                                                                websocket.dataSent
                                                    }
                                                    state.websockets
                                        }
                                    )
                                    (getWebsocketOnData (state.backendApp.subscriptions state.model))

                            Nothing ->
                                addEvent
                                    (WebsocketSendStringEvent Nothing connection2 data)
                                    (Just WebsocketMissing)
                                    state
                    )
        )


closeEventCodeToInternal : Effect.Websocket.CloseEventCode -> Websocket.CloseEventCode
closeEventCodeToInternal closeEventCode =
    case closeEventCode of
        Effect.Websocket.NormalClosure ->
            Websocket.NormalClosure

        Effect.Websocket.GoingAway ->
            Websocket.GoingAway

        Effect.Websocket.ProtocolError ->
            Websocket.ProtocolError

        Effect.Websocket.UnsupportedData ->
            Websocket.UnsupportedData

        Effect.Websocket.NoStatusReceived ->
            Websocket.NoStatusReceived

        Effect.Websocket.AbnormalClosure ->
            Websocket.AbnormalClosure

        Effect.Websocket.InvalidFramePayloadData ->
            Websocket.InvalidFramePayloadData

        Effect.Websocket.PolicyViolation ->
            Websocket.PolicyViolation

        Effect.Websocket.MessageTooBig ->
            Websocket.MessageTooBig

        Effect.Websocket.MissingExtension ->
            Websocket.MissingExtension

        Effect.Websocket.InternalError ->
            Websocket.InternalError

        Effect.Websocket.ServiceRestart ->
            Websocket.ServiceRestart

        Effect.Websocket.TryAgainLater ->
            Websocket.TryAgainLater

        Effect.Websocket.BadGateway ->
            Websocket.BadGateway

        Effect.Websocket.TlsHandshake ->
            Websocket.TlsHandshake

        Effect.Websocket.UnknownCode code ->
            Websocket.UnknownCode code


{-| Simulate the server closing a websocket that the backend opened, delivering the close
event (with the given reason) to the backend's websocket `onClose` listeners. This is the
close-event counterpart to `websocketSendString`, which delivers to the `onData` listeners.
Use it to test how the backend reacts to an unexpected websocket close, such as an
authentication failure.
-}
websocketClose :
    DelayInMs
    -> Effect.Websocket.Connection
    -> Effect.Websocket.CloseEventCode
    -> String
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
websocketClose delay connection closeEventCode reason =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        let
                            connection2 : Websocket.Connection
                            connection2 =
                                Effect.Websocket.connectionToInternal connection
                        in
                        case SeqDict.get connection2 state.websockets of
                            Just websocket ->
                                List.foldl
                                    (\msg state2 ->
                                        handleBackendUpdate
                                            (currentTime state2)
                                            (msg
                                                { code = closeEventCodeToInternal closeEventCode
                                                , reason = reason
                                                }
                                            )
                                            state2
                                    )
                                    (addEvent
                                        (WebsocketCloseEvent Nothing connection2 closeEventCode reason)
                                        (case websocket.closedAt of
                                            Just _ ->
                                                Just WebsocketClosed

                                            Nothing ->
                                                Nothing
                                        )
                                        { state
                                            | websockets =
                                                SeqDict.insert
                                                    connection2
                                                    { websocket
                                                        | closedAt =
                                                            Maybe.withDefault (currentTime state) websocket.closedAt |> Just
                                                    }
                                                    state.websockets
                                        }
                                    )
                                    (getWebsocketOnCloseForConnection connection2 (state.backendApp.subscriptions state.model))

                            Nothing ->
                                addEvent
                                    (WebsocketCloseEvent Nothing connection2 closeEventCode reason)
                                    (Just WebsocketMissing)
                                    state
                    )
        )


{-| Simulate the server closing a websocket that the backend opened, delivering the close
event (with the given reason) to the backend's websocket `onClose` listeners. This is the
close-event counterpart to `websocketSendString`, which delivers to the `onData` listeners.
Use it to test how the backend reacts to an unexpected websocket close, such as an
authentication failure.
-}
frontendWebsocketClose :
    ClientId
    -> DelayInMs
    -> Effect.Websocket.Connection
    -> Effect.Websocket.CloseEventCode
    -> String
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
frontendWebsocketClose clientId delay connection closeEventCode reason =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        let
                            connection2 : Websocket.Connection
                            connection2 =
                                Effect.Websocket.connectionToInternal connection
                        in
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                case SeqDict.get connection2 frontend.websockets of
                                    Just websocket ->
                                        List.foldl
                                            (\msg state2 ->
                                                handleFrontendUpdate
                                                    clientId
                                                    (currentTime state2)
                                                    (msg
                                                        { code = closeEventCodeToInternal closeEventCode
                                                        , reason = reason
                                                        }
                                                    )
                                                    state2
                                            )
                                            (addEvent
                                                (WebsocketCloseEvent (Just clientId) connection2 closeEventCode reason)
                                                (case websocket.closedAt of
                                                    Just _ ->
                                                        Just WebsocketClosed

                                                    Nothing ->
                                                        Nothing
                                                )
                                                { state
                                                    | frontends =
                                                        SeqDict.insert
                                                            clientId
                                                            { frontend
                                                                | websockets =
                                                                    SeqDict.insert
                                                                        connection2
                                                                        { websocket
                                                                            | closedAt =
                                                                                Maybe.withDefault (currentTime state) websocket.closedAt
                                                                                    |> Just
                                                                        }
                                                                        frontend.websockets
                                                            }
                                                            state.frontends
                                                }
                                            )
                                            (getWebsocketOnCloseForConnection
                                                connection2
                                                (state.frontendApp.subscriptions frontend.model)
                                            )

                                    Nothing ->
                                        addEvent
                                            (WebsocketCloseEvent (Just clientId) connection2 closeEventCode reason)
                                            (Just WebsocketMissing)
                                            state

                            Nothing ->
                                addEvent
                                    (WebsocketCloseEvent (Just clientId) connection2 closeEventCode reason)
                                    (Just (ClientIdNotFound clientId))
                                    state
                    )
        )


frontendWebsocketSendString : ClientId -> DelayInMs -> Effect.Websocket.Connection -> String -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
frontendWebsocketSendString clientId delay connection data =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        let
                            connection2 : Websocket.Connection
                            connection2 =
                                Effect.Websocket.connectionToInternal connection
                        in
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                case SeqDict.get connection2 frontend.websockets of
                                    Just websocket ->
                                        List.foldl
                                            (\msg state2 ->
                                                handleFrontendUpdate clientId (currentTime state2) (msg data) state2
                                            )
                                            (addEvent
                                                (WebsocketSendStringEvent (Just clientId) connection2 data)
                                                (case websocket.closedAt of
                                                    Just _ ->
                                                        Just WebsocketClosed

                                                    Nothing ->
                                                        Nothing
                                                )
                                                { state
                                                    | frontends =
                                                        SeqDict.insert
                                                            clientId
                                                            { frontend
                                                                | websockets =
                                                                    SeqDict.insert
                                                                        connection2
                                                                        { websocket
                                                                            | dataSent =
                                                                                Array.push
                                                                                    { sentAt = currentTime state, data = data }
                                                                                    websocket.dataSent
                                                                        }
                                                                        frontend.websockets
                                                            }
                                                            state.frontends
                                                }
                                            )
                                            (getWebsocketOnData (state.frontendApp.subscriptions frontend.model))

                                    Nothing ->
                                        addEvent
                                            (WebsocketSendStringEvent (Just clientId) connection2 data)
                                            (Just WebsocketMissing)
                                            state

                            Nothing ->
                                addEvent
                                    (WebsocketSendStringEvent (Just clientId) connection2 data)
                                    (ClientIdNotFound clientId |> Just)
                                    state
                    )
        )


setNetworkLatency : ClientId -> DelayInMs -> Latency -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
setNetworkLatency clientId delay latency =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                addEvent
                                    (SetLatency clientId latency)
                                    Nothing
                                    { state
                                        | frontends =
                                            SeqDict.insert
                                                clientId
                                                { frontend
                                                    | toBackendLatency = Duration.milliseconds latency.toBackendLatency
                                                    , toFrontendLatency = Duration.milliseconds latency.toFrontendLatency
                                                }
                                                state.frontends
                                    }

                            Nothing ->
                                addEvent (SetLatency clientId latency) (ClientIdNotFound clientId |> Just) state
                    )
        )


{-| -}
type KeyOptions
    = Key_ShiftHeld
    | Key_CtrlHeld
    | Key_MetaHeld
    | Key_AltHeld


{-| <https://developer.mozilla.org/en-US/docs/Web/API/Element/wheel_event>
-}
type WheelOptions
    = DeltaX Float
    | DeltaZ Float
    | DeltaMode DeltaMode


{-| <https://developer.mozilla.org/en-US/docs/Web/API/WheelEvent/deltaMode>. The default is DeltaPixels so it's not included here
-}
type DeltaMode
    = DeltaLines
    | DeltaPages


{-| -}
type PointerOptions
    = PointerId Int
    | ScreenXY Float Float
    | PageXY Float Float
    | ClientXY Float Float
    | ShiftHeld
    | CtrlHeld
    | MetaHeld
    | AltHeld
    | PointerType String
    | IsNotPrimary
    | PointerWidth Float
    | PointerHeight Float
    | PointerPressure Float
    | PointerTilt Float Float
    | PointerButton Button


{-| Start a end-to-end test

    import Backend
    import Effect.Test
    import Frontend
    import Test exposing (Test)
    import Url

    config =
        { frontendApp = Frontend.appFunctions
        , backendApp = Backend.appFunctions
        , handleHttpRequest = always Effect.Test.NetworkErrorResponse
        , handlePortToJs = always Nothing
        , handleFileUpload = always Effect.Test.UnhandledFileUpload
        , handleMultipleFilesUpload = always Effect.Test.UnhandledMultiFileUpload
        , domain = unsafeUrl "https://my-app.lamdera.app"
        }

    test : Test
    test =
        Effect.Test.start "myButton is clickable"
            |> Effect.Test.connectFrontend
                sessionId0
                myDomain
                { width = 1920, height = 1080 }
                (\( state, frontendActions ) ->
                    state
                        |> frontendActions.click { htmlId = "myButton" }
                )
            |> Effect.Test.toTest

    unsafeUrl : String -> Url
    unsafeUrl urlText =
        case Url.fromString urlText of
            Just url ->
                url

            Nothing ->
                unsafeUrl urlText

-}
start :
    String
    -> Time.Posix
    -> Config toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List (Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
start testName startTime2 config actions =
    let
        ( backend, cmd ) =
            config.backendApp.init

        state : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        state =
            { testName = testName
            , frontendApp = config.frontendApp
            , backendApp = config.backendApp
            , model = backend
            , history = Array.empty
            , pendingEffects = Array.fromList [ { cmds = flattenEffects SeqDict.empty cmd, createdAt = startTime2, stepIndex = 0 } ]
            , frontends = SeqDict.empty
            , counter = 0
            , elapsedTime = Quantity.zero
            , startTime = startTime2
            , toBackend = []
            , timers = getTimers (config.backendApp.subscriptions backend) |> SeqDict.map (\_ _ -> { startTime = startTime2 })
            , testErrors = []
            , httpRequests = []
            , websockets = SeqDict.empty
            , fileUploads = []
            , multipleFileUploads = []
            , handleHttpRequest = config.handleHttpRequest
            , handlePortToJs = config.handlePortToJs
            , portRequests = []
            , portBytesRequests = []
            , handleFileUpload = config.handleFileUpload
            , handleMultipleFilesUpload = config.handleMultipleFilesUpload
            , domain = config.domain
            , snapshots = []
            , downloads = []
            }
                |> addEvent (BackendInitEvent cmd) Nothing
    in
    foldList (List.map (\(Action a) -> a) actions) (Start state) |> EndToEndTest


{-| -}
group :
    List (Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
group list =
    Action (AndThen (\state -> foldList (List.map (\(Action a) -> a) list) (Start state)))


{-| All actions and events that happen within this group can be minimized in the UI.
Useful for organizing different parts of your end to end test.
-}
collapsableGroup :
    String
    -> List (Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
collapsableGroup name list =
    Action
        (AndThen
            (\state ->
                addEvent (CollapsableGroupStart name Nothing) Nothing state
                    |> Start
                    |> foldList (List.map (\(Action a) -> a) list)
                    |> NextStep (addEvent (CollapsableGroupEnd name) Nothing)
            )
        )


{-| Say why a set of steps is there. The [viewer](#viewer) shows it as a note while those steps play, and as a chapter in the list of steps. If one of them fails, the note is part of the error message, so you know what it was that broke.

    Effect.Test.explain
        { title = "Sam guesses out loud"
        , why = "Everyone can see the guess move, but only Dillon knows if it's close."
        , at = Effect.Test.beside sam.clientId (Dom.id "depth")
        }
        [ sam.click 100 (Dom.id "deeper")
        , maya.checkView 100 (Test.Html.Query.has [ Test.Html.Selector.text "51 m" ])
        ]

Use this sparingly. The steps already say what happens, so a note that repeats them ("Sam clicks deeper") is only in the way. It's for the motivation, when that isn't obvious: a rule of your app, a bug that came back, or something that must not be on the screen. Most tests don't need any, and more than a few in one test are hard to follow. To only organize steps, use [`collapsableGroup`](#collapsableGroup).

-}
explain :
    { title : String, why : String, at : NotePosition }
    -> List (Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
explain { title, why, at } list =
    Action
        (AndThen
            (\state ->
                addEvent (CollapsableGroupStart title (Just { title = title, why = why, at = at })) Nothing state
                    |> Start
                    |> foldList (List.map (\(Action a) -> a) list)
                    |> NextStep (addEvent (CollapsableGroupEnd title) Nothing)
            )
        )


{-| Where the note from [`explain`](#explain) goes.
-}
type NotePosition
    = Caption
    | Beside ClientId HtmlId


{-| Underneath the screens, for something that's about all of them.
-}
caption : NotePosition
caption =
    Caption


{-| Close to an element on someone's screen, with an arrow to it. The note stays out of the way of whatever gets clicked, and if the element isn't there the note is a [`caption`](#caption).
-}
beside : ClientId -> HtmlId -> NotePosition
beside =
    Beside


type alias Explanation =
    { title : String, why : String, at : NotePosition }


{-| What was being explained when something went wrong for the first time, starting with the big picture.
-}
explanationsAtError : Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) -> List Explanation
explanationsAtError history =
    Array.foldl
        (\event state ->
            if state.isDone then
                state

            else
                let
                    open : List (Maybe Explanation)
                    open =
                        case event.eventType of
                            CollapsableGroupStart _ explanation ->
                                explanation :: state.open

                            CollapsableGroupEnd _ ->
                                List.drop 1 state.open

                            _ ->
                                state.open
                in
                { open = open, isDone = not (List.isEmpty event.testErrors) }
        )
        { open = [], isDone = False }
        history
        |> .open
        |> List.filterMap identity
        |> List.reverse


firstErrorToString : TestError -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> String
firstErrorToString error state =
    List.map
        (\{ title, why } -> String.join "\n" (List.filter (\text -> text /= "") [ title, why ]) ++ "\n\n")
        (explanationsAtError state.history)
        ++ [ testErrorToString error ]
        |> String.concat


{-| -}
getTimers : Subscription restriction backendMsg -> SeqDict Duration { msg : Nonempty (Time.Posix -> backendMsg) }
getTimers backendSub =
    case backendSub of
        Effect.Internal.SubBatch batch ->
            List.foldl
                (\sub dict ->
                    SeqDict.foldl
                        (\duration value dict2 ->
                            SeqDict.update
                                duration
                                (\maybe ->
                                    (case maybe of
                                        Just data ->
                                            { msg = List.Nonempty.append value.msg data.msg }

                                        Nothing ->
                                            value
                                    )
                                        |> Just
                                )
                                dict2
                        )
                        dict
                        (getTimers sub)
                )
                SeqDict.empty
                batch

        Effect.Internal.TimeEvery duration msg ->
            SeqDict.singleton duration { msg = List.Nonempty.singleton msg }

        Effect.Internal.OnAnimationFrame msg ->
            SeqDict.singleton animationFrame { msg = List.Nonempty.singleton msg }

        Effect.Internal.OnAnimationFrameDelta msg ->
            SeqDict.singleton animationFrame { msg = List.Nonempty.singleton (\_ -> msg animationFrame) }

        _ ->
            SeqDict.empty


{-| Directly trigger an update on the backend. Normally you shouldn't need to do this as things like Time.every and completed tasks will generate updates automatically.
-}
backendUpdate :
    DelayInMs
    -> backendMsg
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
backendUpdate delayInMs backendMsg =
    Action
        (\instructions ->
            wait (Duration.milliseconds delayInMs) instructions
                |> NextStep
                    (\state ->
                        handleBackendUpdate
                            (currentTime state)
                            backendMsg
                            (addEvent (TestEvent Nothing ("Trigger BackendMsg: " ++ Debug.toString backendMsg)) Nothing state)
                    )
        )


{-| -}
getClientDisconnectSubs : Effect.Internal.Subscription BackendOnly backendMsg -> List (SessionId -> ClientId -> backendMsg)
getClientDisconnectSubs backendSub =
    case backendSub of
        Effect.Internal.SubBatch batch ->
            List.foldl (\sub list -> getClientDisconnectSubs sub ++ list) [] batch

        Effect.Internal.OnDisconnect msg ->
            [ \sessionId clientId ->
                msg
                    (Effect.Lamdera.sessionIdToString sessionId |> Effect.Internal.SessionId)
                    (Effect.Lamdera.clientIdToString clientId |> Effect.Internal.ClientId)
            ]

        _ ->
            []


{-| -}
getClientConnectSubs : Effect.Internal.Subscription BackendOnly backendMsg -> List (SessionId -> ClientId -> backendMsg)
getClientConnectSubs backendSub =
    case backendSub of
        Effect.Internal.SubBatch batch ->
            List.foldl (\sub list -> getClientConnectSubs sub ++ list) [] batch

        Effect.Internal.OnConnect msg ->
            [ \sessionId clientId ->
                msg
                    (Effect.Lamdera.sessionIdToString sessionId |> Effect.Internal.SessionId)
                    (Effect.Lamdera.clientIdToString clientId |> Effect.Internal.ClientId)
            ]

        _ ->
            []


{-| -}
getWebsocketOnData : Effect.Internal.Subscription r msg -> List (String -> msg)
getWebsocketOnData sub =
    case sub of
        Effect.Internal.SubBatch batch ->
            List.foldl (\sub2 list -> getWebsocketOnData sub2 ++ list) [] batch

        Effect.Internal.WebsocketListen _ onData _ ->
            [ onData ]

        _ ->
            []


{-| -}
getWebsocketOnClose : Effect.Internal.Subscription r msg -> List ({ code : Websocket.CloseEventCode, reason : String } -> msg)
getWebsocketOnClose sub =
    case sub of
        Effect.Internal.SubBatch batch ->
            List.foldl (\sub2 list -> getWebsocketOnClose sub2 ++ list) [] batch

        Effect.Internal.WebsocketListen _ _ onClose ->
            [ onClose ]

        _ ->
            []


{-| Like `getWebsocketOnClose`, but only returns the close listeners registered for a
specific connection. Used by `websocketClose` so that closing one websocket doesn't fire
the close listeners of every other open websocket.
-}
getWebsocketOnCloseForConnection : Websocket.Connection -> Effect.Internal.Subscription r msg -> List ({ code : Websocket.CloseEventCode, reason : String } -> msg)
getWebsocketOnCloseForConnection connection sub =
    case sub of
        Effect.Internal.SubBatch batch ->
            List.foldl (\sub2 list -> getWebsocketOnCloseForConnection connection sub2 ++ list) [] batch

        Effect.Internal.WebsocketListen listenConnection _ onClose ->
            if listenConnection == connection then
                [ onClose ]

            else
                []

        _ ->
            []


{-| Add a frontend client to the end to end test

    import Effect.Test
    import Test exposing (Test)
    import Url

    testApp =
        Effect.Test.testApp
            Frontend.appFunctions
            Backend.appFunctions
            (always NetworkError_)
            (always Nothing)
            (always Nothing)
            (unsafeUrl "https://my-app.lamdera.app")

    test : Test
    test =
        testApp "myButton is clickable"
            |> Effect.Test.connectFrontend
                sessionId0
                "/"
                { width = 1920, height = 1080 }
                (\( state, frontendActions ) ->
                    state
                        |> frontendActions.click { htmlId = "myButton" }
                )
            |> Effect.Test.toTest

    unsafeUrl : String -> Url
    unsafeUrl urlText =
        case Url.fromString urlText of
            Just url ->
                url

            Nothing ->
                unsafeUrl urlText

-}
connectFrontend :
    DelayInMs
    -> SessionId
    -> String
    -> { width : Int, height : Int }
    ->
        (FrontendActions toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
         -> List (Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
connectFrontend delay sessionId url windowSize andThenFunc =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> AndThen
                    (\state ->
                        let
                            clientId : ClientId
                            clientId =
                                "clientId " ++ String.fromInt state.counter |> Effect.Lamdera.clientIdFromString

                            maybeUrl : Maybe Url
                            maybeUrl =
                                normalizeUrl state.domain url

                            ( frontend, cmd ) =
                                state.frontendApp.init
                                    (Maybe.withDefault state.domain maybeUrl)
                                    (Effect.Browser.Navigation.fromInternalKey MockNavigationKey)

                            subscriptions : Subscription FrontendOnly frontendMsg
                            subscriptions =
                                state.frontendApp.subscriptions frontend

                            state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                            state2 =
                                { state
                                    | frontends =
                                        SeqDict.insert
                                            clientId
                                            { model = frontend
                                            , sessionId = sessionId
                                            , pendingEffects =
                                                Array.fromList
                                                    [ { cmds =
                                                            flattenEffects
                                                                -- This frontends doesn't include the one we are just now connecting but it shouldn't matter since it's only used for flattening backend broadcasts
                                                                state.frontends
                                                                cmd
                                                      , createdAt = currentTime state
                                                      , stepIndex = Array.length state.history
                                                      }
                                                    ]
                                            , toFrontend = []
                                            , timers = getTimers subscriptions |> SeqDict.map (\_ _ -> { startTime = currentTime state })
                                            , navigation =
                                                { url = Maybe.withDefault state.domain maybeUrl
                                                , backUrls = []
                                                , forwardUrls = []
                                                }
                                            , windowSize = windowSize
                                            , toBackendLatency = Quantity.zero
                                            , toFrontendLatency = Quantity.zero
                                            , websockets = SeqDict.empty
                                            }
                                            state.frontends
                                    , counter = state.counter + 1
                                }
                                    |> addEvent
                                        (FrontendInitEvent { clientId = clientId, cmds = cmd })
                                        (case maybeUrl of
                                            Just _ ->
                                                Nothing

                                            Nothing ->
                                                InvalidFrontendConnectUrl url |> Just
                                        )

                            list :
                                List
                                    (Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
                            list =
                                andThenFunc
                                    { clientId = clientId
                                    , keyDown = keyDown clientId
                                    , keyUp = keyUp clientId
                                    , pointerDown = userPointerEvent "pointerdown" UserPointerDownEvent clientId
                                    , pointerUp = userPointerEvent "pointerup" UserPointerUpEvent clientId
                                    , pointerEnter = userPointerEvent "pointerenter" UserPointerEnterEvent clientId
                                    , pointerOut = userPointerEvent "pointerout" UserPointerOutEvent clientId
                                    , pointerCancel = userPointerEvent "pointercancel" UserPointerCancelEvent clientId
                                    , pointerMove = userPointerEvent "pointermove" UserPointerMoveEvent clientId
                                    , pointerLeave = userPointerEvent "pointerleave" UserPointerLeaveEvent clientId
                                    , pointerOver = userPointerEvent "pointerover" UserPointerOverEvent clientId
                                    , touchCancel = userTouchEvent "touchcancel" UserTouchCancelEvent clientId
                                    , touchStart = userTouchEvent "touchstart" UserTouchStartEvent clientId
                                    , touchEnd = userTouchEvent "touchend" UserTouchEndEvent clientId
                                    , touchMove = userTouchEvent "touchmove" UserTouchMoveEvent clientId
                                    , mouseEnter = userMouseEvent "mouseenter" UserMouseEnterEvent clientId
                                    , mouseLeave = userMouseEvent "mouseleave" UserMouseLeaveEvent clientId
                                    , mouseUp = userMouseEvent "mouseup" UserMouseUpEvent clientId
                                    , mouseDown = userMouseEvent "mousedown" UserMouseDownEvent clientId
                                    , mouseMove = userMouseEvent "mousemove" UserMouseMoveEvent clientId
                                    , mouseOut = userMouseEvent "mouseout" UserMouseOutEvent clientId
                                    , mouseOver = userMouseEvent "mouseover" UserMouseOverEvent clientId
                                    , wheel = userWheelEvent clientId
                                    , focus = focusEvent clientId
                                    , blur = blurEvent clientId
                                    , click = click clientId
                                    , input = input clientId
                                    , clickLink = clickLink clientId
                                    , resizeWindow = resizeWindow clientId
                                    , checkView = checkView clientId
                                    , update = frontendUpdate clientId
                                    , sendToBackend = sendToBackend clientId
                                    , snapshotView = snapshotView clientId
                                    , checkModel = checkFrontend clientId
                                    , custom = custom clientId
                                    , portEvent = portEvent clientId
                                    , portEventBytes = portEventBytes clientId
                                    , navigateForward = navigateForwardAction clientId
                                    , navigateBack = navigateBackAction clientId
                                    , setNetworkLatency = setNetworkLatency clientId
                                    , websocketSendString = frontendWebsocketSendString clientId
                                    , websocketClose = frontendWebsocketClose clientId
                                    }
                        in
                        getClientConnectSubs (state2.backendApp.subscriptions state2.model)
                            |> List.foldl
                                (\msg state3 ->
                                    handleBackendUpdate (currentTime state3) (msg sessionId clientId) state3
                                )
                                state2
                            |> Start
                            |> foldList (List.map (\(Action a) -> a) list)
                            |> disconnectFrontend clientId
                    )
        )


{-| -}
type alias Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel =
    { eventType : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , time : Time.Posix
    , frontends : SeqDict ClientId (EventFrontend frontendModel)
    , backend : backendModel
    , testErrors : List TestError
    , cachedElmValue : Maybe { diff : ElmValue, noDiff : ElmValue }
    , isFromTimer : Bool
    }


{-| -}
type alias EventFrontend frontendModel =
    { model : frontendModel
    , sessionId : SessionId
    , url : Url
    , windowSize : { width : Int, height : Int }
    }


{-| -}
type EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    = UpdateFromFrontendEvent { clientId : ClientId, toBackend : toBackend, cmds : Command BackendOnly toFrontend backendMsg, stepIndex : Int }
    | UpdateFromBackendEvent { clientId : ClientId, toFrontend : toFrontend, cmds : Command FrontendOnly toBackend frontendMsg, stepIndex : Int }
    | BackendUpdateEvent backendMsg (Command BackendOnly toFrontend backendMsg)
    | FrontendUpdateEvent ClientId frontendMsg (Command FrontendOnly toBackend frontendMsg)
    | BackendInitEvent (Command BackendOnly toFrontend backendMsg)
    | FrontendInitEvent { clientId : ClientId, cmds : Command FrontendOnly toBackend frontendMsg }
    | CheckStateEvent { checkType : CheckType }
    | UserInputEvent { clientId : ClientId, inputType : UserInputType }
    | TestEvent (Maybe ClientId) String
    | SnapshotEvent { clientId : ClientId, name : String }
    | ManuallySendToBackend { clientId : ClientId, toBackend : toBackend }
    | ManuallySendPortEvent { clientId : ClientId, portName : String, value : Json.Encode.Value }
    | ManuallySendPortBytesEvent { clientId : ClientId, portName : String, value : Bytes }
    | EffectFailedEvent (Maybe ClientId) FailedEffect
    | NavigateBack ClientId
    | NavigateForward ClientId
    | SetLatency ClientId Latency
    | CollapsableGroupStart String (Maybe Explanation)
    | CollapsableGroupEnd String
    | WebsocketSendStringEvent (Maybe ClientId) Websocket.Connection String
    | WebsocketCloseEvent (Maybe ClientId) Websocket.Connection Effect.Websocket.CloseEventCode String


{-| -}
type alias Latency =
    { toBackendLatency : DelayInMs, toFrontendLatency : DelayInMs }


type FailedEffect
    = PushUrlFailed
    | ReplaceUrlFailed
    | HttpRequestFailed
    | FileSelectFailed
    | FilesSelectFailed


{-| -}
type UserInputType
    = UserClicksButton HtmlId
    | UserInputsText HtmlId String
    | UserPressesKey HtmlId KeyEvent (List KeyOptions)
    | UserClicksLink String
    | UserResizesWindow { width : Int, height : Int }
    | UserPointerDownEvent HtmlId PointerEvent
    | UserPointerUpEvent HtmlId PointerEvent
    | UserPointerEnterEvent HtmlId PointerEvent
    | UserPointerLeaveEvent HtmlId PointerEvent
    | UserPointerOutEvent HtmlId PointerEvent
    | UserPointerMoveEvent HtmlId PointerEvent
    | UserPointerOverEvent HtmlId PointerEvent
    | UserPointerCancelEvent HtmlId PointerEvent
    | UserTouchCancelEvent HtmlId TouchEvent
    | UserTouchStartEvent HtmlId TouchEvent
    | UserTouchEndEvent HtmlId TouchEvent
    | UserTouchMoveEvent HtmlId TouchEvent
    | UserMouseEnterEvent HtmlId PointerEvent
    | UserMouseLeaveEvent HtmlId PointerEvent
    | UserMouseOutEvent HtmlId PointerEvent
    | UserMouseMoveEvent HtmlId PointerEvent
    | UserMouseOverEvent HtmlId PointerEvent
    | UserMouseUpEvent HtmlId PointerEvent
    | UserMouseDownEvent HtmlId PointerEvent
    | UserFocusEvent HtmlId
    | UserBlurEvent HtmlId
    | UserWheelEvent HtmlId
    | UserCustomEvent HtmlId String Json.Encode.Value


{-| -}
type CheckType
    = CheckFrontendView ClientId (() -> Maybe String)
    | CheckFrontendState ClientId
    | CheckState
    | CheckBackend


{-| -}
handleFrontendUpdate :
    ClientId
    -> Time.Posix
    -> frontendMsg
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
handleFrontendUpdate clientId time msg state =
    case SeqDict.get clientId state.frontends of
        Just frontend ->
            let
                ( newModel, cmd ) =
                    state.frontendApp.update msg frontend.model

                subscriptions : Subscription FrontendOnly frontendMsg
                subscriptions =
                    state.frontendApp.subscriptions newModel

                newTimers : SeqDict Duration { msg : Nonempty (Time.Posix -> frontendMsg) }
                newTimers =
                    getTimers subscriptions
            in
            { state
                | frontends =
                    SeqDict.insert
                        clientId
                        { frontend
                            | model = newModel
                            , pendingEffects =
                                Array.push
                                    { cmds = flattenEffects state.frontends cmd
                                    , createdAt = currentTime state
                                    , stepIndex = Array.length state.history
                                    }
                                    frontend.pendingEffects
                            , timers =
                                SeqDict.merge
                                    (\duration _ dict -> SeqDict.insert duration { startTime = time } dict)
                                    (\_ _ _ dict -> dict)
                                    (\duration _ dict -> SeqDict.remove duration dict)
                                    newTimers
                                    frontend.timers
                                    frontend.timers
                        }
                        state.frontends
            }
                |> addEvent (FrontendUpdateEvent clientId msg cmd) Nothing

        Nothing ->
            state


{-| -}
handleBackendUpdate :
    Time.Posix
    -> backendMsg
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
handleBackendUpdate time msg state =
    let
        ( newModel, cmd ) =
            state.backendApp.update msg state.model

        subscriptions : Subscription BackendOnly backendMsg
        subscriptions =
            state.backendApp.subscriptions newModel

        newTimers : SeqDict Duration { msg : Nonempty (Time.Posix -> backendMsg) }
        newTimers =
            getTimers subscriptions
    in
    { state
        | model = newModel
        , pendingEffects =
            Array.push
                { cmds = flattenEffects state.frontends cmd
                , createdAt = currentTime state
                , stepIndex = Array.length state.history
                }
                state.pendingEffects
        , timers =
            SeqDict.merge
                (\duration _ dict -> SeqDict.insert duration { startTime = time } dict)
                (\_ _ _ dict -> dict)
                (\duration _ dict -> SeqDict.remove duration dict)
                newTimers
                state.timers
                state.timers
    }
        |> addEvent (BackendUpdateEvent msg cmd) Nothing


{-| -}
type alias ToFrontendData toFrontend =
    { toFrontend : toFrontend, stepIndex : Int }


{-| -}
handleUpdateFromBackend :
    ClientId
    -> Time.Posix
    -> ToFrontendData toFrontend
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
handleUpdateFromBackend clientId time { toFrontend, stepIndex } state =
    case SeqDict.get clientId state.frontends of
        Just frontendState ->
            let
                ( newModel, cmd ) =
                    state.frontendApp.updateFromBackend toFrontend frontendState.model

                subscriptions : Subscription FrontendOnly frontendMsg
                subscriptions =
                    state.frontendApp.subscriptions newModel

                newTimers : SeqDict Duration { msg : Nonempty (Time.Posix -> frontendMsg) }
                newTimers =
                    getTimers subscriptions
            in
            { state
                | frontends =
                    SeqDict.insert
                        clientId
                        { frontendState
                            | model = newModel
                            , pendingEffects =
                                Array.push
                                    { cmds = flattenEffects state.frontends cmd
                                    , createdAt = currentTime state
                                    , stepIndex = Array.length state.history
                                    }
                                    frontendState.pendingEffects
                            , timers =
                                SeqDict.merge
                                    (\duration _ dict -> SeqDict.insert duration { startTime = time } dict)
                                    (\_ _ _ dict -> dict)
                                    (\duration _ dict -> SeqDict.remove duration dict)
                                    newTimers
                                    frontendState.timers
                                    frontendState.timers
                        }
                        state.frontends
            }
                |> addEvent
                    (UpdateFromBackendEvent
                        { clientId = clientId
                        , toFrontend = toFrontend
                        , cmds = cmd
                        , stepIndex = stepIndex
                        }
                    )
                    Nothing

        Nothing ->
            state


{-| -}
handleUpdateFromFrontend :
    ToBackendData toBackend
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
handleUpdateFromFrontend { sessionId, clientId, toBackend, stepIndex } state =
    let
        ( newModel, cmd ) =
            state.backendApp.updateFromFrontend sessionId clientId toBackend state.model

        subscriptions : Subscription BackendOnly backendMsg
        subscriptions =
            state.backendApp.subscriptions newModel

        newTimers : SeqDict Duration { msg : Nonempty (Time.Posix -> backendMsg) }
        newTimers =
            getTimers subscriptions
    in
    { state
        | model = newModel
        , pendingEffects =
            Array.push
                { cmds = flattenEffects state.frontends cmd
                , createdAt = currentTime state
                , stepIndex = Array.length state.history
                }
                state.pendingEffects
        , timers =
            SeqDict.merge
                (\duration _ dict -> SeqDict.insert duration { startTime = currentTime state } dict)
                (\_ _ _ dict -> dict)
                (\duration _ dict -> SeqDict.remove duration dict)
                newTimers
                state.timers
                state.timers
    }
        |> addEvent
            (UpdateFromFrontendEvent { clientId = clientId, toBackend = toBackend, cmds = cmd, stepIndex = stepIndex })
            Nothing


{-| -}
addEvent :
    EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Maybe TestError
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
addEvent eventType maybeError state =
    { state
        | history =
            Array.push
                { eventType = eventType
                , time = currentTime state
                , frontends =
                    SeqDict.map
                        (\_ a ->
                            { model = a.model
                            , sessionId = a.sessionId
                            , url = a.navigation.url
                            , windowSize = a.windowSize
                            }
                        )
                        state.frontends
                , backend = state.model
                , testErrors = maybeToList maybeError
                , cachedElmValue = Nothing
                , isFromTimer = False
                }
                state.history
        , testErrors = state.testErrors ++ maybeToList maybeError
    }


{-| -}
maybeToList : Maybe a -> List a
maybeToList maybe =
    case maybe of
        Just a ->
            [ a ]

        Nothing ->
            []


{-| -}
snapshotView :
    ClientId
    -> DelayInMs
    -> { name : String }
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
snapshotView clientId delay data =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                { state
                                    | snapshots =
                                        { name = data.name
                                        , body = state.frontendApp.view frontend.model |> .body
                                        , width = frontend.windowSize.width
                                        , height = frontend.windowSize.height
                                        }
                                            :: state.snapshots
                                }
                                    |> addEvent
                                        (SnapshotEvent { clientId = clientId, name = data.name })
                                        Nothing

                            Nothing ->
                                addEvent
                                    (SnapshotEvent { clientId = clientId, name = data.name })
                                    (Just (ClientIdNotFound clientId))
                                    state
                    )
        )


{-| -}
type alias KeyEvent =
    String


{-| -}
type alias PointerEvent =
    ( Float, Float )


{-| -}
type alias MouseEvent =
    ( Float, Float )


{-| -}
type alias TouchEvent =
    { changedTouches : List Touch
    , targetTouches : List Touch
    }


{-| -}
type alias Touch =
    { id : Int
    , clientPos : ( Float, Float )
    , pagePos : ( Float, Float )
    , screenPos : ( Float, Float )
    }


{-| -}
keyDown :
    ClientId
    -> DelayInMs
    -> HtmlId
    -> KeyEvent
    -> List KeyOptions
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
keyDown clientId delay htmlId key options =
    let
        event2 =
            List.foldl
                (\option state ->
                    case option of
                        Key_ShiftHeld ->
                            { state | shiftKey = True }

                        Key_CtrlHeld ->
                            { state | ctrlKey = True }

                        Key_MetaHeld ->
                            { state | metaKey = True }

                        Key_AltHeld ->
                            { state | altKey = True }
                )
                { ctrlKey = False, shiftKey = False, metaKey = False, altKey = False }
                options
    in
    userEvent
        delay
        (UserPressesKey htmlId key options)
        clientId
        htmlId
        ( "keydown"
        , Json.Encode.object
            [ ( "key", Json.Encode.string key )
            , ( "altKey", Json.Encode.bool event2.altKey )
            , ( "ctrlKey", Json.Encode.bool event2.ctrlKey )
            , ( "metaKey", Json.Encode.bool event2.metaKey )
            , ( "shiftKey", Json.Encode.bool event2.shiftKey )
            ]
        )


{-| -}
keyUp :
    ClientId
    -> DelayInMs
    -> HtmlId
    -> KeyEvent
    -> List KeyOptions
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
keyUp clientId delay htmlId key options =
    let
        event2 =
            List.foldl
                (\option state ->
                    case option of
                        Key_ShiftHeld ->
                            { state | shiftKey = True }

                        Key_CtrlHeld ->
                            { state | ctrlKey = True }

                        Key_MetaHeld ->
                            { state | metaKey = True }

                        Key_AltHeld ->
                            { state | altKey = True }
                )
                { ctrlKey = False, shiftKey = False, metaKey = False, altKey = False }
                options
    in
    userEvent
        delay
        (UserPressesKey htmlId key options)
        clientId
        htmlId
        ( "keyup"
        , Json.Encode.object
            [ ( "key", Json.Encode.string key )
            , ( "altKey", Json.Encode.bool event2.altKey )
            , ( "ctrlKey", Json.Encode.bool event2.ctrlKey )
            , ( "metaKey", Json.Encode.bool event2.metaKey )
            , ( "shiftKey", Json.Encode.bool event2.shiftKey )
            ]
        )


{-| -}
type Button
    = MainButton
    | MiddleButton
    | SecondButton
    | BackButton
    | ForwardButton


{-| -}
userTouchEvent :
    String
    -> (HtmlId -> TouchEvent -> UserInputType)
    -> ClientId
    -> DelayInMs
    -> HtmlId
    -> TouchEvent
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
userTouchEvent eventName userEventFunc clientId delay htmlId event =
    let
        touchJson : Touch -> Json.Encode.Value
        touchJson event2 =
            Json.Encode.object
                [ ( "identifier", Json.Encode.int event2.id )
                , ( "clientX", Json.Encode.float (Tuple.first event2.clientPos) )
                , ( "clientY", Json.Encode.float (Tuple.second event2.clientPos) )
                , ( "pageX", Json.Encode.float (Tuple.first event2.pagePos) )
                , ( "pageY", Json.Encode.float (Tuple.second event2.pagePos) )
                , ( "screenX", Json.Encode.float (Tuple.first event2.screenPos) )
                , ( "screenY", Json.Encode.float (Tuple.second event2.screenPos) )
                ]
    in
    userEvent
        delay
        (userEventFunc htmlId event)
        clientId
        htmlId
        ( eventName
        , Json.Encode.object
            [ ( "ctrlKey", Json.Encode.bool False )
            , ( "shiftKey", Json.Encode.bool False )
            , ( "metaKey", Json.Encode.bool False )
            , ( "altKey", Json.Encode.bool False )
            , ( "changedTouches", Json.Encode.list touchJson event.changedTouches )
            , ( "targetTouches", Json.Encode.list touchJson event.targetTouches )
            , ( "touches"
              , event.changedTouches
                    ++ event.targetTouches
                    |> List.map (\a -> ( a.id, a ))
                    |> SeqDict.fromList
                    |> SeqDict.values
                    |> Json.Encode.list touchJson
              )
            ]
        )


{-| -}
userPointerEvent :
    String
    -> (HtmlId -> PointerEvent -> UserInputType)
    -> ClientId
    -> DelayInMs
    -> HtmlId
    -> PointerEvent
    -> List PointerOptions
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
userPointerEvent eventName userEventFunc clientId delay htmlId event options =
    let
        eventOptions =
            projectPointerEventOptions event options
    in
    userEvent
        delay
        (userEventFunc htmlId event)
        clientId
        htmlId
        ( eventName
        , Json.Encode.object
            [ ( "ctrlKey", Json.Encode.bool eventOptions.ctrlKey )
            , ( "shiftKey", Json.Encode.bool eventOptions.shiftKey )
            , ( "metaKey", Json.Encode.bool eventOptions.metaKey )
            , ( "altKey", Json.Encode.bool eventOptions.altKey )
            , ( "clientX", Json.Encode.float eventOptions.clientX )
            , ( "clientY", Json.Encode.float eventOptions.clientY )
            , ( "x", Json.Encode.float eventOptions.clientX )
            , ( "y", Json.Encode.float eventOptions.clientY )
            , ( "offsetX", Json.Encode.float (Tuple.first event) )
            , ( "offsetY", Json.Encode.float (Tuple.second event) )
            , ( "pageX", Json.Encode.float eventOptions.pageX )
            , ( "pageY", Json.Encode.float eventOptions.pageY )
            , ( "screenX", Json.Encode.float eventOptions.screenX )
            , ( "screenY", Json.Encode.float eventOptions.screenY )
            , ( "button"
              , Json.Encode.int
                    (case eventOptions.button of
                        MainButton ->
                            0

                        MiddleButton ->
                            1

                        SecondButton ->
                            2

                        BackButton ->
                            3

                        ForwardButton ->
                            4
                    )
              )
            , ( "pointerType", Json.Encode.string eventOptions.pointerType )
            , ( "pointerId", Json.Encode.int eventOptions.pointerId )
            , ( "isPrimary", Json.Encode.bool eventOptions.isPrimary )
            , ( "width", Json.Encode.float eventOptions.width )
            , ( "height", Json.Encode.float eventOptions.height )
            , ( "pressure", Json.Encode.float eventOptions.pressure )
            , ( "tiltX", Json.Encode.float eventOptions.tiltX )
            , ( "tiltY", Json.Encode.float eventOptions.tiltY )
            ]
        )


projectPointerEventOptions :
    ( Float, Float )
    -> List PointerOptions
    ->
        { ctrlKey : Bool
        , shiftKey : Bool
        , metaKey : Bool
        , altKey : Bool
        , clientX : Float
        , clientY : Float
        , pageX : Float
        , pageY : Float
        , screenX : Float
        , screenY : Float
        , pointerId : Int
        , pointerType : String
        , width : Float
        , height : Float
        , tiltX : Float
        , tiltY : Float
        , pressure : Float
        , isPrimary : Bool
        , button : Button
        }
projectPointerEventOptions offsetPos options =
    List.foldl
        (\option state ->
            case option of
                PointerType a ->
                    { state | pointerType = a }

                PointerId int ->
                    { state | pointerId = int }

                ScreenXY x y ->
                    { state | screenX = x, screenY = y }

                PageXY x y ->
                    { state | pageX = x, pageY = y }

                ClientXY x y ->
                    { state | clientX = x, clientY = y }

                ShiftHeld ->
                    { state | shiftKey = True }

                CtrlHeld ->
                    { state | ctrlKey = True }

                MetaHeld ->
                    { state | metaKey = True }

                AltHeld ->
                    { state | altKey = True }

                IsNotPrimary ->
                    { state | isPrimary = False }

                PointerWidth float ->
                    { state | width = float }

                PointerHeight float ->
                    { state | height = float }

                PointerPressure float ->
                    { state | pressure = float }

                PointerTilt x y ->
                    { state | tiltX = x, tiltY = y }

                PointerButton button2 ->
                    { state | button = button2 }
        )
        { ctrlKey = False
        , shiftKey = False
        , metaKey = False
        , altKey = False
        , clientX = Tuple.first offsetPos
        , clientY = Tuple.second offsetPos
        , pageX = Tuple.first offsetPos
        , pageY = Tuple.second offsetPos
        , screenX = Tuple.first offsetPos
        , screenY = Tuple.second offsetPos
        , pointerId = 0
        , pointerType = ""
        , width = 1
        , height = 1
        , tiltX = 0
        , tiltY = 0
        , pressure = 1
        , isPrimary = True
        , button = MainButton
        }
        options


userWheelEvent :
    ClientId
    -> DelayInMs
    -> HtmlId
    -> Float
    -> ( Float, Float )
    -> List WheelOptions
    -> List PointerOptions
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
userWheelEvent clientId delay htmlId deltaY offsetPos wheelOptions options =
    let
        eventOptions =
            projectPointerEventOptions offsetPos options

        event3 =
            List.foldl
                (\option state ->
                    case option of
                        DeltaX a ->
                            { state | deltaX = a }

                        DeltaZ a ->
                            { state | deltaZ = a }

                        DeltaMode deltaMode ->
                            { state
                                | deltaMode =
                                    case deltaMode of
                                        DeltaLines ->
                                            1

                                        DeltaPages ->
                                            2
                            }
                )
                { deltaX = 0, deltaZ = 0, deltaMode = 0 }
                wheelOptions
    in
    userEvent
        delay
        (UserWheelEvent htmlId)
        clientId
        htmlId
        ( "wheel"
        , Json.Encode.object
            [ ( "deltaX", Json.Encode.float event3.deltaX )
            , ( "deltaY", Json.Encode.float deltaY )
            , ( "deltaZ", Json.Encode.float event3.deltaZ )
            , ( "deltaMode", Json.Encode.float event3.deltaMode )
            , ( "ctrlKey", Json.Encode.bool eventOptions.ctrlKey )
            , ( "shiftKey", Json.Encode.bool eventOptions.shiftKey )
            , ( "metaKey", Json.Encode.bool eventOptions.metaKey )
            , ( "altKey", Json.Encode.bool eventOptions.altKey )
            , ( "clientX", Json.Encode.float eventOptions.clientX )
            , ( "clientY", Json.Encode.float eventOptions.clientY )
            , ( "x", Json.Encode.float eventOptions.clientX )
            , ( "y", Json.Encode.float eventOptions.clientY )
            , ( "offsetX", Json.Encode.float (Tuple.first offsetPos) )
            , ( "offsetY", Json.Encode.float (Tuple.second offsetPos) )
            , ( "pageX", Json.Encode.float eventOptions.pageX )
            , ( "pageY", Json.Encode.float eventOptions.pageY )
            , ( "screenX", Json.Encode.float eventOptions.screenX )
            , ( "screenY", Json.Encode.float eventOptions.screenY )
            , ( "button"
              , Json.Encode.int
                    (case eventOptions.button of
                        MainButton ->
                            0

                        MiddleButton ->
                            1

                        SecondButton ->
                            2

                        BackButton ->
                            3

                        ForwardButton ->
                            4
                    )
              )
            ]
        )


custom :
    ClientId
    -> DelayInMs
    -> HtmlId
    -> String
    -> Json.Encode.Value
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
custom clientId delay htmlId eventName value =
    userEvent delay (UserCustomEvent htmlId eventName value) clientId htmlId ( eventName, value )


navigateForwardAction : ClientId -> DelayInMs -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
navigateForwardAction clientId delay =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                let
                                    navigation : NavigationHistory
                                    navigation =
                                        navigateForward 1 frontend.navigation
                                in
                                handleFrontendUpdate clientId
                                    (currentTime state)
                                    (state.frontendApp.onUrlChange navigation.url)
                                    (addEvent
                                        (NavigateForward clientId)
                                        Nothing
                                        { state
                                            | frontends =
                                                SeqDict.insert
                                                    clientId
                                                    { frontend | navigation = navigation }
                                                    state.frontends
                                        }
                                    )

                            Nothing ->
                                addEvent (NavigateForward clientId) (ClientIdNotFound clientId |> Just) state
                    )
        )


navigateBackAction : ClientId -> DelayInMs -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
navigateBackAction clientId delay =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                let
                                    navigation : NavigationHistory
                                    navigation =
                                        navigateBack 1 frontend.navigation
                                in
                                handleFrontendUpdate clientId
                                    (currentTime state)
                                    (state.frontendApp.onUrlChange navigation.url)
                                    (addEvent
                                        (NavigateBack clientId)
                                        Nothing
                                        { state
                                            | frontends =
                                                SeqDict.insert
                                                    clientId
                                                    { frontend | navigation = navigation }
                                                    state.frontends
                                        }
                                    )

                            Nothing ->
                                addEvent (NavigateBack clientId) (ClientIdNotFound clientId |> Just) state
                    )
        )


portEvent :
    ClientId
    -> DelayInMs
    -> String
    -> Json.Encode.Value
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
portEvent clientId delay portName value =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                let
                                    msgs : List frontendMsg
                                    msgs =
                                        getPortSubscriptions (state.frontendApp.subscriptions frontend.model)
                                            |> List.filterMap
                                                (\a ->
                                                    if a.portName == portName then
                                                        a.msg value |> Just

                                                    else
                                                        Nothing
                                                )
                                in
                                if List.isEmpty msgs then
                                    addEvent
                                        (ManuallySendPortEvent
                                            { clientId = clientId
                                            , portName = portName
                                            , value = value
                                            }
                                        )
                                        (Just (PortEventNotHandled portName))
                                        state

                                else
                                    List.foldl
                                        (handleFrontendUpdate clientId (currentTime state))
                                        (addEvent
                                            (ManuallySendPortEvent
                                                { clientId = clientId
                                                , portName = portName
                                                , value = value
                                                }
                                            )
                                            Nothing
                                            state
                                        )
                                        msgs

                            Nothing ->
                                addEvent
                                    (ManuallySendPortEvent
                                        { clientId = clientId
                                        , portName = portName
                                        , value = value
                                        }
                                    )
                                    (Just (ClientIdNotFound clientId))
                                    state
                    )
        )


portEventBytes :
    ClientId
    -> DelayInMs
    -> String
    -> Bytes
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
portEventBytes clientId delay portName value =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                let
                                    msgs : List frontendMsg
                                    msgs =
                                        getPortBytesSubscriptions (state.frontendApp.subscriptions frontend.model)
                                            |> List.filterMap
                                                (\a ->
                                                    if a.portName == portName then
                                                        a.msg value |> Just

                                                    else
                                                        Nothing
                                                )
                                in
                                if List.isEmpty msgs then
                                    addEvent
                                        (ManuallySendPortBytesEvent
                                            { clientId = clientId
                                            , portName = portName
                                            , value = value
                                            }
                                        )
                                        (Just (PortEventNotHandled portName))
                                        state

                                else
                                    List.foldl
                                        (handleFrontendUpdate clientId (currentTime state))
                                        (addEvent
                                            (ManuallySendPortBytesEvent
                                                { clientId = clientId
                                                , portName = portName
                                                , value = value
                                                }
                                            )
                                            Nothing
                                            state
                                        )
                                        msgs

                            Nothing ->
                                addEvent
                                    (ManuallySendPortBytesEvent
                                        { clientId = clientId
                                        , portName = portName
                                        , value = value
                                        }
                                    )
                                    (Just (ClientIdNotFound clientId))
                                    state
                    )
        )


{-| -}
userMouseEvent :
    String
    -> (HtmlId -> PointerEvent -> UserInputType)
    -> ClientId
    -> DelayInMs
    -> HtmlId
    -> PointerEvent
    -> List PointerOptions
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
userMouseEvent eventName userEventFunc clientId delay htmlId event options =
    let
        eventOptions =
            projectPointerEventOptions event options
    in
    userEvent
        delay
        (userEventFunc htmlId event)
        clientId
        htmlId
        ( eventName
        , Json.Encode.object
            [ ( "ctrlKey", Json.Encode.bool eventOptions.ctrlKey )
            , ( "shiftKey", Json.Encode.bool eventOptions.shiftKey )
            , ( "metaKey", Json.Encode.bool eventOptions.metaKey )
            , ( "altKey", Json.Encode.bool eventOptions.altKey )
            , ( "clientX", Json.Encode.float eventOptions.clientX )
            , ( "clientY", Json.Encode.float eventOptions.clientY )
            , ( "x", Json.Encode.float eventOptions.clientX )
            , ( "y", Json.Encode.float eventOptions.clientY )
            , ( "offsetX", Json.Encode.float (Tuple.first event) )
            , ( "offsetY", Json.Encode.float (Tuple.second event) )
            , ( "pageX", Json.Encode.float eventOptions.pageX )
            , ( "pageY", Json.Encode.float eventOptions.pageY )
            , ( "screenX", Json.Encode.float eventOptions.screenX )
            , ( "screenY", Json.Encode.float eventOptions.screenY )
            , ( "button"
              , Json.Encode.int
                    (case eventOptions.button of
                        MainButton ->
                            0

                        MiddleButton ->
                            1

                        SecondButton ->
                            2

                        BackButton ->
                            3

                        ForwardButton ->
                            4
                    )
              )
            ]
        )


{-| -}
focusEvent :
    ClientId
    -> DelayInMs
    -> HtmlId
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
focusEvent clientId delay htmlId =
    userEvent delay (UserFocusEvent htmlId) clientId htmlId Test.Html.Event.focus


{-| -}
blurEvent :
    ClientId
    -> DelayInMs
    -> HtmlId
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
blurEvent clientId delay htmlId =
    userEvent delay (UserBlurEvent htmlId) clientId htmlId Test.Html.Event.blur


{-| -}
click :
    ClientId
    -> DelayInMs
    -> HtmlId
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
click clientId delay htmlId =
    userEvent delay (UserClicksButton htmlId) clientId htmlId Test.Html.Event.click


{-| -}
input :
    ClientId
    -> DelayInMs
    -> HtmlId
    -> String
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
input clientId delay htmlId text_ =
    userEvent delay (UserInputsText htmlId text_) clientId htmlId (Test.Html.Event.input text_)


{-| -}
normalizeUrl : Url -> String -> Maybe Url
normalizeUrl domainUrl path =
    let
        domain =
            Url.toString domainUrl
    in
    if String.startsWith "/" path then
        (if String.endsWith "/" domain then
            String.dropRight 1 domain ++ path

         else
            domain ++ path
        )
            |> Url.fromString

    else
        Nothing


{-| -}
clickLink :
    ClientId
    -> DelayInMs
    -> String
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
clickLink clientId delay data =
    Action
        (\instructions ->
            let
                event : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                event =
                    UserInputEvent { clientId = clientId, inputType = UserClicksLink data }
            in
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                if String.startsWith "http://" data || String.startsWith "https://" data then
                                    addEvent
                                        event
                                        ("This event is for internal links like /home or /user/?a=0. Simulating the user clicking on links that lead to another website is not supported."
                                            |> CustomError
                                            |> Just
                                        )
                                        state

                                else
                                    case
                                        state.frontendApp.view frontend.model
                                            |> .body
                                            |> Html.div []
                                            |> Test.Html.Query.fromHtml
                                            |> Test.Html.Query.findAll [ Test.Html.Selector.attribute (Html.Attributes.href data) ]
                                            |> Test.Html.Query.count
                                                (\count ->
                                                    if count > 0 then
                                                        Expect.pass

                                                    else
                                                        Expect.fail ("Expected at least one link pointing to " ++ data)
                                                )
                                            |> Test.Runner.getFailureReason
                                    of
                                        Nothing ->
                                            case normalizeUrl state.domain data of
                                                Just url ->
                                                    handleFrontendUpdate
                                                        clientId
                                                        (currentTime state)
                                                        (state.frontendApp.onUrlRequest (Internal url))
                                                        (addEvent event Nothing state)

                                                Nothing ->
                                                    addEvent event (Just (InvalidLinkUrl data)) state

                                        Just _ ->
                                            addEvent
                                                event
                                                (Just (CustomError ("Couldn't find a link pointing to \"" ++ data ++ "\"")))
                                                state

                            Nothing ->
                                addEvent event (Just (ClientIdNotFound clientId)) state
                    )
        )


{-| -}
resizeWindow :
    ClientId
    -> DelayInMs
    -> { width : Int, height : Int }
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
resizeWindow clientId delay windowSize =
    Action
        (\instructions ->
            let
                event : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                event =
                    UserInputEvent { clientId = clientId, inputType = UserResizesWindow windowSize }
            in
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                let
                                    msgs : List frontendMsg
                                    msgs =
                                        state.frontendApp.subscriptions frontend.model
                                            |> getWindowResizeSubscriptions
                                            |> List.map (\{ msg } -> msg windowSize.width windowSize.height)
                                in
                                List.foldl
                                    (handleFrontendUpdate clientId (currentTime state))
                                    (addEvent
                                        event
                                        Nothing
                                        { state
                                            | frontends =
                                                SeqDict.insert
                                                    clientId
                                                    { frontend | windowSize = windowSize }
                                                    state.frontends
                                        }
                                    )
                                    msgs

                            Nothing ->
                                addEvent event (Just (ClientIdNotFound clientId)) state
                    )
        )


{-| -}
userEvent :
    DelayInMs
    -> UserInputType
    -> ClientId
    -> HtmlId
    -> ( String, Json.Encode.Value )
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
userEvent delay userInputType clientId htmlId event =
    Action
        (\instructions ->
            let
                htmlIdString : String
                htmlIdString =
                    Effect.Browser.Dom.idToString htmlId

                eventType : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                eventType =
                    UserInputEvent { clientId = clientId, inputType = userInputType }
            in
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                let
                                    query : Test.Html.Query.Single frontendMsg
                                    query =
                                        state.frontendApp.view frontend.model
                                            |> .body
                                            |> Html.div []
                                            |> Test.Html.Query.fromHtml
                                            |> Test.Html.Query.find [ Test.Html.Selector.id htmlIdString ]
                                in
                                case Test.Html.Event.simulate event query |> Test.Html.Event.toResult of
                                    Ok msg ->
                                        handleFrontendUpdate clientId (currentTime state) msg (addEvent eventType Nothing state)

                                    Err error ->
                                        let
                                            foundNodeEventMissing : String
                                            foundNodeEventMissing =
                                                "Event.expectEvent: I found a node, but it does not listen for \""
                                                    ++ Tuple.first event
                                                    ++ "\""

                                            wrongNumberOfNodes : String
                                            wrongNumberOfNodes =
                                                "Query.find always expects to find 1 element, but it found "

                                            decodeError : String
                                            decodeError =
                                                "Problem with the given value:"

                                            error2 : String
                                            error2 =
                                                if String.startsWith decodeError error then
                                                    "I found the node with the correct ID and it has the event listener I'm looking for. But the value passed into it gave the following Json.Decode error:"
                                                        ++ String.dropLeft (String.length decodeError) error

                                                else if String.startsWith wrongNumberOfNodes error then
                                                    case String.dropLeft (String.length wrongNumberOfNodes) error |> String.split " " of
                                                        head :: _ ->
                                                            case String.toInt head of
                                                                Just 0 ->
                                                                    "I couldn't find a node with that ID. Make sure you have have Html.Attributes.id \"" ++ htmlIdString ++ "\" in the input node's attributes (or whatever function in your chosen UI package produces this attribute)."

                                                                Just _ ->
                                                                    "I found " ++ head ++ " nodes with Html.Attributes.id \"" ++ htmlIdString ++ "\". I don't know which one to use! Make sure IDs are unique."

                                                                Nothing ->
                                                                    error

                                                        [] ->
                                                            error

                                                else if String.startsWith foundNodeEventMissing error then
                                                    "A node with that ID was found but it's missing an event listener for \"" ++ Tuple.first event ++ "\""

                                                else
                                                    error
                                        in
                                        addEvent eventType (Just (UserEventError htmlId error2)) state

                            Nothing ->
                                addEvent eventType (Just (ClientIdNotFound clientId)) state
                    )
        )


{-| -}
disconnectFrontend :
    ClientId
    -> EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
disconnectFrontend clientId instructions =
    wait (Duration.milliseconds 100) instructions
        |> AndThen
            (\state ->
                case SeqDict.get clientId state.frontends of
                    Just frontend ->
                        let
                            state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                            state2 =
                                getClientDisconnectSubs (state.backendApp.subscriptions state.model)
                                    |> List.foldl
                                        (\msg state3 ->
                                            handleBackendUpdate (currentTime state3) (msg frontend.sessionId clientId) state3
                                        )
                                        state
                        in
                        Start { state2 | frontends = SeqDict.remove clientId state2.frontends }

                    Nothing ->
                        Start state
            )


sendToBackend :
    ClientId
    -> DelayInMs
    -> toBackend
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
sendToBackend clientId delay toBackend =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> NextStep
                    (\state ->
                        case SeqDict.get clientId state.frontends of
                            Just frontend ->
                                handleUpdateFromFrontend
                                    { sessionId = frontend.sessionId
                                    , clientId = clientId
                                    , toBackend = toBackend
                                    , stepIndex = Array.length state.history
                                    }
                                    (addEvent
                                        (ManuallySendToBackend { clientId = clientId, toBackend = toBackend })
                                        Nothing
                                        state
                                    )

                            Nothing ->
                                addEvent
                                    (ManuallySendToBackend { clientId = clientId, toBackend = toBackend })
                                    (Just (ClientIdNotFound clientId))
                                    state
                    )
        )


{-| -}
animationFrame : Duration
animationFrame =
    Duration.seconds (1 / 60)


{-| -}
timerEndTimes : SeqDict Duration { startTime : Time.Posix } -> List { endTime : Time.Posix, duration : Duration }
timerEndTimes dict =
    List.map
        (\( duration, a ) -> { endTime = Duration.addTo a.startTime duration, duration = duration })
        (SeqDict.toList dict)


{-| Find the first minimum element in a list using a comparable transformation. Copied from elm-community/list-extra package
-}
minimumBy : (a -> comparable) -> List a -> Maybe a
minimumBy f ls =
    let
        minBy x ( y, fy ) =
            let
                fx =
                    f x
            in
            if fx < fy then
                ( x, fx )

            else
                ( y, fy )
    in
    case ls of
        [ l_ ] ->
            Just l_

        l_ :: ls_ ->
            Just (Tuple.first (List.foldl minBy ( l_, f l_ ) ls_))

        _ ->
            Nothing


{-| -}
currentTime : { a | elapsedTime : Duration, startTime : Time.Posix } -> Time.Posix
currentTime state =
    Time.posixToMillis state.startTime + elapsedTimeInMillis state |> Time.millisToPosix


{-| -}
elapsedTimeInMillis : { a | elapsedTime : Duration } -> Int
elapsedTimeInMillis state =
    Duration.inMilliseconds state.elapsedTime |> round


{-| -}
getTriggersTimerMsgs :
    (model -> Subscription restriction msg)
    -> { c | timers : SeqDict Duration { startTime : Time.Posix }, model : model }
    -> Time.Posix
    -> { triggeredMsgs : List msg, completedDurations : List Duration }
getTriggersTimerMsgs subscriptionsFunc state endTime =
    let
        completedDurations : List Duration
        completedDurations =
            List.filterMap
                (\b ->
                    if Time.posixToMillis b.endTime <= Time.posixToMillis endTime then
                        Just b.duration

                    else
                        Nothing
                )
                (timerEndTimes state.timers)
    in
    { triggeredMsgs =
        subscriptionsFunc state.model
            |> getTimers
            |> SeqDict.filter (\duration _ -> List.member duration completedDurations)
            |> SeqDict.values
            |> List.concatMap (\value -> List.Nonempty.toList value.msg)
            |> List.map (\msg -> msg endTime)
    , completedDurations = completedDurations
    }


{-| -}
hasPendingEffects : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
hasPendingEffects state =
    let
        hasEffectsHelper pendingEffects =
            Array.foldl
                (\{ cmds } hasEffects -> hasEffects || not (List.isEmpty cmds))
                False
                pendingEffects
    in
    hasEffectsHelper state.pendingEffects
        || List.any (\a -> hasEffectsHelper a.pendingEffects) (SeqDict.values state.frontends)


{-| Remember that the latest event was caused by a timer (or animation frame) rather than by something else that happened in the test.
-}
markAsFromTimer :
    State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
markAsFromTimer state =
    { state | history = updateAt (Array.length state.history - 1) (\event -> { event | isFromTimer = True }) state.history }


{-| -}
simulateStep :
    Duration
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
simulateStep timeLeft state =
    case
        timerEndTimes state.timers
            ++ List.concatMap (\( _, frontend ) -> timerEndTimes frontend.timers) (SeqDict.toList state.frontends)
            |> minimumBy (\a -> Time.posixToMillis a.endTime)
    of
        Just nextTimerEnd ->
            let
                delta : Duration
                delta =
                    Duration.from (currentTime state) nextTimerEnd.endTime
            in
            if
                hasPendingEffects state
                    && (timeLeft |> Quantity.greaterThanOrEqualTo animationFrame)
                    && (delta |> Quantity.greaterThan animationFrame)
            then
                simulateStep
                    (timeLeft |> Quantity.minus animationFrame)
                    (runEffects { state | elapsedTime = Quantity.plus animationFrame state.elapsedTime })

            else if delta |> Quantity.lessThanOrEqualTo timeLeft then
                let
                    state2 =
                        let
                            { triggeredMsgs, completedDurations } =
                                getTriggersTimerMsgs state.backendApp.subscriptions state nextTimerEnd.endTime
                        in
                        List.foldl
                            (\msg state4 -> handleBackendUpdate nextTimerEnd.endTime msg state4 |> markAsFromTimer)
                            { state | timers = List.foldl SeqDict.remove state.timers completedDurations }
                            triggeredMsgs

                    state3 =
                        SeqDict.foldl
                            (\clientId frontend state4 ->
                                let
                                    { triggeredMsgs, completedDurations } =
                                        getTriggersTimerMsgs state4.frontendApp.subscriptions frontend nextTimerEnd.endTime
                                in
                                List.foldl
                                    (\msg state5 -> handleFrontendUpdate clientId nextTimerEnd.endTime msg state5 |> markAsFromTimer)
                                    { state4
                                        | frontends =
                                            SeqDict.insert
                                                clientId
                                                { frontend | timers = List.foldl SeqDict.remove frontend.timers completedDurations }
                                                state4.frontends
                                    }
                                    triggeredMsgs
                            )
                            state2
                            state2.frontends
                in
                simulateStep
                    (timeLeft |> Quantity.minus delta)
                    (runEffects { state3 | elapsedTime = Duration.from state3.startTime nextTimerEnd.endTime })

            else
                { state | elapsedTime = Quantity.plus state.elapsedTime timeLeft }

        Nothing ->
            if hasPendingEffects state && (timeLeft |> Quantity.greaterThanOrEqualTo animationFrame) then
                simulateStep
                    (timeLeft |> Quantity.minus animationFrame)
                    (runEffects { state | elapsedTime = Quantity.plus animationFrame state.elapsedTime })

            else
                { state | elapsedTime = Quantity.plus state.elapsedTime timeLeft }


{-| Simulate the passage of time.
This will trigger any subscriptions like `Browser.onAnimationFrame` or `Time.every` along the way.

If you need to simulate a large passage of time and are finding that it's taking too long to run, try `fastForward` instead.

-}
wait :
    Duration
    -> EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
wait duration =
    NextStep (simulateStep duration)


{-| Similar to `wait` but this will not trigger any `Browser.onAnimationFrame` or `Time.every` subscriptions.

This is useful if you need to move the clock forward a week and it would take too long to simulate it perfectly.

-}
fastForward : Duration -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
fastForward duration =
    Action
        (NextStep
            (\state ->
                addEvent
                    (TestEvent
                        Nothing
                        ("Fast forward " ++ String.fromFloat (Duration.inSeconds duration) ++ "s (skip timer events)")
                    )
                    Nothing
                    { state | elapsedTime = Quantity.plus state.elapsedTime duration }
            )
        )


{-| Sometimes you need to decide what should happen next based on some current state.
To do that you can write something like this:

    import Effect.Test

    Effect.Test.andThen
        100 -- Simulate 100 milliseconds before performing this action
        (\data ->
            case List.filterMap isLoginEmail data.httpRequests |> List.head of
                Just loginEmail ->
                    [ Effect.Test.connectFrontend
                        100
                        sessionIdFromEmail
                        "/user-overview"
                        (\clientIdFromEmail ->
                            [ ... ]
                        )
                    ]

                Nothing ->
                    [ Effect.Test.checkState (\_ -> Err "Should have gotten a login email") ]
        )

-}
andThen :
    DelayInMs
    -> (Data frontendModel backendModel -> List (Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    -> Action toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
andThen delay andThenFunc =
    Action
        (\instructions ->
            wait (Duration.milliseconds delay) instructions
                |> AndThen
                    (\state ->
                        foldList (andThenFunc (stateToData state) |> List.map (\(Action a) -> a)) (Start state)
                    )
        )


foldList : List (a -> a) -> a -> a
foldList list a =
    List.foldl (\item state -> state |> item) a list


{-| -}
runEffects :
    State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
runEffects state =
    let
        oldState =
            state

        { stillPending, ready } =
            readyEffects Nothing state.pendingEffects state

        state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        state2 =
            Array.foldl
                (\a state6 -> List.foldl (runBackendEffects a.stepIndex) state6 a.cmds)
                { state | pendingEffects = stillPending }
                ready
    in
    SeqDict.foldl
        (\clientId frontend state3 ->
            let
                pending =
                    readyEffects (Just clientId) frontend.pendingEffects oldState

                frontend2 : FrontendState toBackend frontendMsg frontendModel toFrontend
                frontend2 =
                    { frontend | pendingEffects = pending.stillPending }
            in
            Array.foldl
                (\a state6 -> List.foldl (runFrontendEffects frontend2.sessionId clientId a.stepIndex) state6 a.cmds)
                { state3 | frontends = SeqDict.insert clientId frontend2 state3.frontends }
                pending.ready
        )
        state2
        state2.frontends
        |> runNetwork


type alias PendingEffect r toMsg msg =
    { cmds : List (FlattenedCommand r toMsg msg)
    , createdAt : Time.Posix
    , stepIndex : Int
    }


readyEffects :
    Maybe ClientId
    -> Array (PendingEffect r toMsg msg)
    ->
        { a
            | frontends : SeqDict ClientId { b | toFrontendLatency : Duration, toBackendLatency : Duration }
            , elapsedTime : Duration
            , startTime : Time.Posix
        }
    -> { stillPending : Array (PendingEffect r toMsg msg), ready : Array (PendingEffect r toMsg msg) }
readyEffects maybeClientId pendingEffects state =
    Array.foldl
        (\pendingEffect c ->
            let
                { stillPending, ready } =
                    readyEffectsHelper maybeClientId state pendingEffect.createdAt pendingEffect.cmds
            in
            case stillPending of
                [] ->
                    { stillPending = c.stillPending, ready = Array.push { pendingEffect | cmds = ready } c.ready }

                _ ->
                    { stillPending = Array.push { pendingEffect | cmds = stillPending } c.stillPending
                    , ready = Array.push { pendingEffect | cmds = ready } c.ready
                    }
        )
        { stillPending = Array.empty, ready = Array.empty }
        pendingEffects


readyEffectsHelper :
    Maybe ClientId
    ->
        { a
            | frontends : SeqDict ClientId { b | toFrontendLatency : Duration, toBackendLatency : Duration }
            , elapsedTime : Duration
            , startTime : Time.Posix
        }
    -> Time.Posix
    -> List (FlattenedCommand r toMsg msg)
    -> { stillPending : List (FlattenedCommand r toMsg msg), ready : List (FlattenedCommand r toMsg msg) }
readyEffectsHelper maybeClientId state createdAt effects =
    List.foldl
        (\effect { stillPending, ready } ->
            case effect of
                FlattenedCommand_SendToBackend _ ->
                    case maybeClientId of
                        Just clientId ->
                            case SeqDict.get clientId state.frontends of
                                Just frontend ->
                                    if Duration.from createdAt (currentTime state) |> Quantity.lessThan frontend.toBackendLatency then
                                        { stillPending = effect :: stillPending, ready = ready }

                                    else
                                        { stillPending = stillPending, ready = effect :: ready }

                                Nothing ->
                                    { stillPending = stillPending, ready = ready }

                        Nothing ->
                            { stillPending = stillPending, ready = ready }

                FlattenedCommand_NavigationPushUrl _ _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_NavigationReplaceUrl _ _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_NavigationBack _ _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_NavigationForward _ _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_NavigationLoad _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_NavigationReload ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_NavigationReloadAndSkipCache ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_Task _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_Port _ _ _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_PortBytes _ _ _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_SendToFrontend clientId _ ->
                    case SeqDict.get clientId state.frontends of
                        Just frontend ->
                            if Duration.from createdAt (currentTime state) |> Quantity.lessThan frontend.toFrontendLatency then
                                { stillPending = effect :: stillPending, ready = ready }

                            else
                                { stillPending = stillPending, ready = effect :: ready }

                        Nothing ->
                            { stillPending = stillPending, ready = ready }

                FlattenedCommand_FileDownloadUrl _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_FileDownloadString _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_FileDownloadBytes _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_FileSelectFile _ _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_FileSelectFiles _ _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_HttpCancel _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_HttpTrackedRequest _ ->
                    { stillPending = stillPending, ready = effect :: ready }

                FlattenedCommand_Passthrough _ ->
                    { stillPending = stillPending, ready = effect :: ready }
        )
        { stillPending = [], ready = [] }
        effects
        |> (\{ stillPending, ready } -> { stillPending = List.reverse stillPending, ready = List.reverse ready })


{-| -}
runNetwork :
    State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
runNetwork state =
    let
        state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        state2 =
            List.foldl handleUpdateFromFrontend state state.toBackend
    in
    SeqDict.foldl
        (\clientId frontend state4 ->
            List.foldl
                (handleUpdateFromBackend clientId (currentTime state4))
                { state4 | frontends = SeqDict.insert clientId { frontend | toFrontend = [] } state4.frontends }
                frontend.toFrontend
        )
        { state2 | toBackend = [] }
        state2.frontends


type alias NavigationHistory =
    { backUrls : List Url
    , url : Url
    , forwardUrls : List Url
    }


navigateBack : Int -> NavigationHistory -> NavigationHistory
navigateBack steps navigation =
    if steps > 0 then
        case navigation.backUrls of
            head :: rest ->
                navigateBack
                    (steps - 1)
                    { navigation
                        | url = head
                        , backUrls = rest
                        , forwardUrls = head :: navigation.forwardUrls
                    }

            [] ->
                navigation

    else
        navigation


navigateForward : Int -> NavigationHistory -> NavigationHistory
navigateForward steps navigation =
    if steps > 0 then
        case navigation.forwardUrls of
            head :: rest ->
                navigateForward
                    (steps - 1)
                    { navigation
                        | url = head
                        , forwardUrls = rest
                        , backUrls = head :: navigation.backUrls
                    }

            [] ->
                navigation

    else
        navigation


{-| -}
runFrontendEffects :
    SessionId
    -> ClientId
    -> Int
    -> FlattenedCommand FrontendOnly toBackend frontendMsg
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
runFrontendEffects sessionId clientId stepIndex effectsToPerform state =
    case effectsToPerform of
        FlattenedCommand_SendToBackend toBackend ->
            { state
                | toBackend =
                    state.toBackend
                        ++ [ { sessionId = sessionId
                             , clientId = clientId
                             , toBackend = toBackend
                             , stepIndex = stepIndex
                             }
                           ]
            }

        FlattenedCommand_NavigationPushUrl _ urlText ->
            case normalizeUrl state.domain urlText of
                Just url ->
                    let
                        state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                        state2 =
                            handleFrontendUpdate clientId (currentTime state) (state.frontendApp.onUrlChange url) state
                    in
                    { state2
                        | frontends =
                            SeqDict.updateIfExists clientId
                                (\frontend ->
                                    let
                                        navigation =
                                            frontend.navigation
                                    in
                                    { frontend
                                        | navigation =
                                            { navigation
                                                | url = url
                                                , backUrls = navigation.url :: navigation.backUrls
                                            }
                                    }
                                )
                                state2.frontends
                    }

                Nothing ->
                    addEvent (EffectFailedEvent (Just clientId) PushUrlFailed) (InvalidBrowserNavigationUrl urlText |> Just) state

        FlattenedCommand_NavigationReplaceUrl _ urlText ->
            case normalizeUrl state.domain urlText of
                Just url ->
                    let
                        state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                        state2 =
                            handleFrontendUpdate clientId (currentTime state) (state.frontendApp.onUrlChange url) state
                    in
                    { state2
                        | frontends =
                            SeqDict.updateIfExists clientId
                                (\frontend ->
                                    let
                                        navigation =
                                            frontend.navigation
                                    in
                                    { frontend | navigation = { navigation | url = url } }
                                )
                                state2.frontends
                    }

                Nothing ->
                    addEvent (EffectFailedEvent (Just clientId) ReplaceUrlFailed) (InvalidBrowserNavigationUrl urlText |> Just) state

        FlattenedCommand_NavigationLoad _ ->
            -- TODO
            state

        FlattenedCommand_NavigationBack _ steps ->
            case SeqDict.get clientId state.frontends of
                Just frontend ->
                    let
                        navigation : NavigationHistory
                        navigation =
                            navigateBack steps frontend.navigation

                        state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                        state2 =
                            handleFrontendUpdate
                                clientId
                                (currentTime state)
                                (state.frontendApp.onUrlChange navigation.url)
                                state
                    in
                    { state2
                        | frontends =
                            SeqDict.updateIfExists
                                clientId
                                (\frontend2 -> { frontend2 | navigation = navigation })
                                state2.frontends
                    }

                Nothing ->
                    state

        FlattenedCommand_NavigationForward _ steps ->
            case SeqDict.get clientId state.frontends of
                Just frontend ->
                    let
                        navigation : NavigationHistory
                        navigation =
                            navigateForward steps frontend.navigation

                        state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                        state2 =
                            handleFrontendUpdate
                                clientId
                                (currentTime state)
                                (state.frontendApp.onUrlChange navigation.url)
                                state
                    in
                    { state2
                        | frontends =
                            SeqDict.updateIfExists
                                clientId
                                (\frontend2 -> { frontend2 | navigation = navigation })
                                state2.frontends
                    }

                Nothing ->
                    state

        FlattenedCommand_NavigationReload ->
            -- TODO
            state

        FlattenedCommand_NavigationReloadAndSkipCache ->
            -- TODO
            state

        FlattenedCommand_Task task ->
            let
                ( newState, msg ) =
                    runTask (Just clientId) state task
            in
            handleFrontendUpdate clientId (currentTime newState) msg newState

        FlattenedCommand_Port portName _ value ->
            let
                portRequest =
                    { clientId = clientId, portName = portName, value = value }

                newState =
                    { state | portRequests = portRequest :: state.portRequests }
            in
            case
                newState.handlePortToJs
                    { currentRequest = portRequest
                    , data = stateToData state
                    }
            of
                Just ( responsePortName, responseValue ) ->
                    case SeqDict.get clientId state.frontends of
                        Just frontend ->
                            let
                                msgs : List frontendMsg
                                msgs =
                                    state.frontendApp.subscriptions frontend.model
                                        |> getPortSubscriptions
                                        |> List.filterMap
                                            (\sub ->
                                                if sub.portName == responsePortName then
                                                    Just (sub.msg responseValue)

                                                else
                                                    Nothing
                                            )
                            in
                            List.foldl (handleFrontendUpdate clientId (currentTime state)) newState msgs

                        Nothing ->
                            newState

                Nothing ->
                    newState

        FlattenedCommand_PortBytes portName _ value ->
            { state
                | portBytesRequests =
                    { clientId = clientId, portName = portName, value = value }
                        :: state.portBytesRequests
            }

        FlattenedCommand_SendToFrontend _ _ ->
            state

        FlattenedCommand_FileDownloadUrl _ ->
            -- TODO
            state

        FlattenedCommand_FileDownloadString data ->
            { state
                | downloads =
                    { filename = data.name
                    , mimeType = data.mimeType
                    , content = StringFile data.content
                    , downloadedAt = currentTime state
                    }
                        :: state.downloads
            }

        FlattenedCommand_FileDownloadBytes data ->
            { state
                | downloads =
                    { filename = data.name
                    , mimeType = data.mimeType
                    , content = BytesFile data.content
                    , downloadedAt = currentTime state
                    }
                        :: state.downloads
            }

        FlattenedCommand_FileSelectFile mimeTypes msg ->
            let
                fileUpload : FileUpload
                fileUpload =
                    state.handleFileUpload { mimeTypes = mimeTypes, data = stateToData state }

                time : Time.Posix
                time =
                    currentTime state

                state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                state2 =
                    { state
                        | fileUploads =
                            { uploadedAt = time, uploadedBy = clientId, upload = fileUpload } :: state.fileUploads
                    }
            in
            case fileUpload of
                UploadFile (FileUploadData file) ->
                    handleFrontendUpdate clientId time (msg (Effect.Internal.MockFile file)) state2

                UnhandledFileUpload ->
                    addEvent (EffectFailedEvent (Just clientId) FileSelectFailed) (Just FileUploadNotHandled) state2

        FlattenedCommand_FileSelectFiles mimeTypes msg ->
            let
                fileUpload : MultipleFilesUpload
                fileUpload =
                    state.handleMultipleFilesUpload { mimeTypes = mimeTypes, data = stateToData state }

                time : Time.Posix
                time =
                    currentTime state

                state2 : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                state2 =
                    { state
                        | multipleFileUploads =
                            { uploadedAt = time, uploadedBy = clientId, upload = fileUpload } :: state.multipleFileUploads
                    }
            in
            case fileUpload of
                UploadMultipleFiles (FileUploadData file) files ->
                    handleFrontendUpdate
                        clientId
                        time
                        (msg
                            (Effect.Internal.MockFile file)
                            (List.map (\(FileUploadData a) -> Effect.Internal.MockFile a) files)
                        )
                        state2

                UnhandledMultiFileUpload ->
                    addEvent
                        (EffectFailedEvent (Just clientId) FileSelectFailed)
                        (Just MultipleFilesUploadNotHandled)
                        state2

        FlattenedCommand_HttpCancel _ ->
            -- TODO
            state

        FlattenedCommand_HttpTrackedRequest httpRequest ->
            -- Progress isn't simulated (http requests complete immediately) but the request itself still needs to be made
            let
                ( state2, msg ) =
                    Effect.Internal.trackedHttpRequestToTask httpRequest
                        |> runTask (Just clientId) state
            in
            handleFrontendUpdate clientId (currentTime state2) msg state2

        FlattenedCommand_Passthrough _ ->
            state


{-| -}
getPortSubscriptions :
    Subscription FrontendOnly frontendMsg
    -> List { portName : String, msg : Json.Decode.Value -> frontendMsg }
getPortSubscriptions subscription =
    case subscription of
        Effect.Internal.SubBatch subscriptions ->
            List.concatMap getPortSubscriptions subscriptions

        Effect.Internal.SubPort portName _ msg ->
            [ { portName = portName, msg = msg } ]

        _ ->
            []


{-| -}
getPortBytesSubscriptions :
    Subscription FrontendOnly frontendMsg
    -> List { portName : String, msg : Bytes -> frontendMsg }
getPortBytesSubscriptions subscription =
    case subscription of
        Effect.Internal.SubBatch subscriptions ->
            List.concatMap getPortBytesSubscriptions subscriptions

        Effect.Internal.SubPortBytes portName _ msg ->
            [ { portName = portName, msg = msg } ]

        _ ->
            []


{-| -}
getWindowResizeSubscriptions :
    Subscription FrontendOnly frontendMsg
    -> List { msg : Int -> Int -> frontendMsg }
getWindowResizeSubscriptions subscription =
    case subscription of
        Effect.Internal.SubBatch subscriptions ->
            List.concatMap getWindowResizeSubscriptions subscriptions

        Effect.Internal.OnResize msg ->
            [ { msg = msg } ]

        _ ->
            []


flattenEffects :
    SeqDict ClientId (FrontendState a b c d)
    -> Command restriction toBackend frontendMsg
    -> List (FlattenedCommand restriction toBackend frontendMsg)
flattenEffects frontends effect =
    flattenEffectsHelper frontends effect |> List.reverse


{-| -}
flattenEffectsHelper :
    SeqDict ClientId (FrontendState a b c d)
    -> Command restriction toBackend frontendMsg
    -> List (FlattenedCommand restriction toBackend frontendMsg)
flattenEffectsHelper frontends effect =
    case effect of
        Batch effects ->
            List.concatMap (flattenEffectsHelper frontends) effects

        None ->
            []

        SendToFrontends (Effect.Internal.SessionId sessionId) toMsg ->
            List.filterMap
                (\( clientId, frontend ) ->
                    if Effect.Lamdera.sessionIdToString frontend.sessionId == sessionId then
                        Just (FlattenedCommand_SendToFrontend clientId toMsg)

                    else
                        Nothing
                )
                (SeqDict.toList frontends)

        SendToBackend toMsg ->
            [ FlattenedCommand_SendToBackend toMsg ]

        NavigationPushUrl navigationKey string ->
            [ FlattenedCommand_NavigationPushUrl navigationKey string ]

        NavigationReplaceUrl navigationKey string ->
            [ FlattenedCommand_NavigationReplaceUrl navigationKey string ]

        NavigationBack navigationKey int ->
            [ FlattenedCommand_NavigationBack navigationKey int ]

        NavigationForward navigationKey int ->
            [ FlattenedCommand_NavigationForward navigationKey int ]

        NavigationLoad string ->
            [ FlattenedCommand_NavigationLoad string ]

        NavigationReload ->
            [ FlattenedCommand_NavigationReload ]

        NavigationReloadAndSkipCache ->
            [ FlattenedCommand_NavigationReloadAndSkipCache ]

        Task task ->
            [ FlattenedCommand_Task task ]

        Port string function value ->
            [ FlattenedCommand_Port string function value ]

        PortBytes string function value ->
            [ FlattenedCommand_PortBytes string function value ]

        SendToFrontend (Effect.Internal.ClientId clientId) toMsg ->
            [ FlattenedCommand_SendToFrontend (Effect.Lamdera.clientIdFromString clientId) toMsg ]

        Broadcast toMsg ->
            List.map (\( clientId, _ ) -> FlattenedCommand_SendToFrontend clientId toMsg) (SeqDict.toList frontends)

        FileDownloadUrl record ->
            [ FlattenedCommand_FileDownloadUrl record ]

        FileDownloadString record ->
            [ FlattenedCommand_FileDownloadString record ]

        FileDownloadBytes record ->
            [ FlattenedCommand_FileDownloadBytes record ]

        FileSelectFile strings function ->
            [ FlattenedCommand_FileSelectFile strings function ]

        FileSelectFiles strings function ->
            [ FlattenedCommand_FileSelectFiles strings function ]

        HttpCancel string ->
            [ FlattenedCommand_HttpCancel string ]

        HttpTrackedRequest httpRequest ->
            [ FlattenedCommand_HttpTrackedRequest httpRequest ]

        Passthrough cmd ->
            [ FlattenedCommand_Passthrough cmd ]


type FlattenedCommand restriction toMsg msg
    = FlattenedCommand_SendToBackend toMsg
    | FlattenedCommand_NavigationPushUrl NavigationKey String
    | FlattenedCommand_NavigationReplaceUrl NavigationKey String
    | FlattenedCommand_NavigationBack NavigationKey Int
    | FlattenedCommand_NavigationForward NavigationKey Int
    | FlattenedCommand_NavigationLoad String
    | FlattenedCommand_NavigationReload
    | FlattenedCommand_NavigationReloadAndSkipCache
    | FlattenedCommand_Task (Task restriction msg msg)
    | FlattenedCommand_Port String (Json.Encode.Value -> Cmd msg) Json.Encode.Value
    | FlattenedCommand_PortBytes String (Bytes -> Cmd msg) Bytes
    | FlattenedCommand_SendToFrontend ClientId toMsg
    | FlattenedCommand_FileDownloadUrl { href : String }
    | FlattenedCommand_FileDownloadString { name : String, mimeType : String, content : String }
    | FlattenedCommand_FileDownloadBytes { name : String, mimeType : String, content : Bytes }
    | FlattenedCommand_FileSelectFile (List String) (File -> msg)
    | FlattenedCommand_FileSelectFiles (List String) (File -> List File -> msg)
    | FlattenedCommand_HttpCancel String
    | FlattenedCommand_HttpTrackedRequest (Effect.Internal.TrackedHttpRequest msg)
    | FlattenedCommand_Passthrough (Cmd msg)


{-| -}
runBackendEffects :
    Int
    -> FlattenedCommand BackendOnly toFrontend backendMsg
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
runBackendEffects stepIndex effect state =
    case effect of
        FlattenedCommand_SendToFrontend clientId toFrontend ->
            { state
                | frontends =
                    SeqDict.updateIfExists
                        clientId
                        (\frontend ->
                            { frontend
                                | toFrontend =
                                    frontend.toFrontend
                                        ++ [ { toFrontend = toFrontend, stepIndex = stepIndex } ]
                            }
                        )
                        state.frontends
            }

        FlattenedCommand_Task task ->
            let
                ( state2, msg ) =
                    runTask Nothing state task
            in
            handleBackendUpdate (currentTime state2) msg state2

        FlattenedCommand_SendToBackend _ ->
            state

        FlattenedCommand_NavigationPushUrl _ _ ->
            state

        FlattenedCommand_NavigationReplaceUrl _ _ ->
            state

        FlattenedCommand_NavigationLoad _ ->
            state

        FlattenedCommand_NavigationBack _ _ ->
            state

        FlattenedCommand_NavigationForward _ _ ->
            state

        FlattenedCommand_NavigationReload ->
            state

        FlattenedCommand_NavigationReloadAndSkipCache ->
            state

        FlattenedCommand_Port _ _ _ ->
            state

        FlattenedCommand_PortBytes _ _ _ ->
            state

        FlattenedCommand_FileDownloadUrl _ ->
            state

        FlattenedCommand_FileDownloadString _ ->
            state

        FlattenedCommand_FileDownloadBytes _ ->
            state

        FlattenedCommand_FileSelectFile _ _ ->
            state

        FlattenedCommand_FileSelectFiles _ _ ->
            state

        FlattenedCommand_HttpCancel _ ->
            -- TODO
            state

        FlattenedCommand_HttpTrackedRequest httpRequest ->
            -- Progress isn't simulated (http requests complete immediately) but the request itself still needs to be made
            let
                ( state2, msg ) =
                    Effect.Internal.trackedHttpRequestToTask httpRequest
                        |> runTask Nothing state
            in
            handleBackendUpdate (currentTime state2) msg state2

        FlattenedCommand_Passthrough _ ->
            state


{-| -}
runTask :
    Maybe ClientId
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Task restriction x x
    -> ( State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, x )
runTask maybeClientId state task =
    case task of
        Succeed value ->
            ( state, value )

        Fail value ->
            ( state, value )

        HttpStringTask httpRequest ->
            -- TODO: Implement actual delays to http requests
            let
                request : HttpRequest
                request =
                    { requestedBy =
                        case maybeClientId of
                            Just clientId ->
                                RequestedByFrontend clientId

                            Nothing ->
                                RequestedByBackend
                    , method = httpRequest.method
                    , url = httpRequest.url
                    , body = httpBodyFromInternal httpRequest.body
                    , headers = httpRequest.headers
                    , sentAt = currentTime state
                    , tracker = httpRequest.tracker
                    }

                handleResponse : Http.Response String -> ( State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, x )
                handleResponse a =
                    httpRequest.onRequestComplete a
                        |> runTask maybeClientId { state | httpRequests = request :: state.httpRequests }
            in
            case state.handleHttpRequest { currentRequest = request, data = stateToData state } of
                BadUrlResponse url ->
                    Http.BadUrl_ url |> handleResponse

                TimeoutResponse ->
                    handleResponse Http.Timeout_

                NetworkErrorResponse ->
                    handleResponse Http.NetworkError_

                BadStatusResponse metadata text2 ->
                    Http.BadStatus_ metadata text2 |> handleResponse

                BytesHttpResponse metadata body ->
                    case Bytes.Decode.decode (Bytes.Decode.string (Bytes.width body)) body of
                        Just text2 ->
                            Http.GoodStatus_ metadata text2 |> handleResponse

                        Nothing ->
                            handleHttpResponseWithTestError maybeClientId request httpRequest HttpResponseContainsBytesThatCantConvertToString state

                StringHttpResponse metadata text2 ->
                    Http.GoodStatus_ metadata text2 |> handleResponse

                JsonHttpResponse metadata body ->
                    Http.GoodStatus_ metadata (Json.Encode.encode 0 body) |> handleResponse

                TextureHttpResponse _ _ ->
                    handleHttpResponseWithTestError maybeClientId request httpRequest HttpResponseCantConvertTextureToString state

                UnhandledHttpRequest ->
                    handleHttpResponseWithTestError maybeClientId request httpRequest HttpRequestNotHandled state

        HttpBytesTask httpRequest ->
            -- TODO: Implement actual delays to http requests
            let
                request : HttpRequest
                request =
                    { requestedBy =
                        case maybeClientId of
                            Just clientId ->
                                RequestedByFrontend clientId

                            Nothing ->
                                RequestedByBackend
                    , method = httpRequest.method
                    , url = httpRequest.url
                    , body = httpBodyFromInternal httpRequest.body
                    , headers = httpRequest.headers
                    , sentAt = currentTime state
                    , tracker = httpRequest.tracker
                    }

                handleResponse a =
                    httpRequest.onRequestComplete a
                        |> runTask maybeClientId { state | httpRequests = request :: state.httpRequests }
            in
            case state.handleHttpRequest { currentRequest = request, data = stateToData state } of
                BadUrlResponse url ->
                    Http.BadUrl_ url |> handleResponse

                TimeoutResponse ->
                    handleResponse Http.Timeout_

                NetworkErrorResponse ->
                    handleResponse Http.NetworkError_

                BadStatusResponse metadata text2 ->
                    Http.BadStatus_ metadata (Bytes.Encode.string text2 |> Bytes.Encode.encode) |> handleResponse

                BytesHttpResponse metadata body ->
                    Http.GoodStatus_ metadata body |> handleResponse

                StringHttpResponse metadata text2 ->
                    Http.GoodStatus_ metadata (Bytes.Encode.string text2 |> Bytes.Encode.encode) |> handleResponse

                JsonHttpResponse metadata body ->
                    Http.GoodStatus_
                        metadata
                        (Json.Encode.encode 0 body |> Bytes.Encode.string |> Bytes.Encode.encode)
                        |> handleResponse

                TextureHttpResponse _ _ ->
                    handleHttpResponseWithTestError maybeClientId request httpRequest HttpResponseCantConvertTextureToString state

                UnhandledHttpRequest ->
                    handleHttpResponseWithTestError maybeClientId request httpRequest HttpRequestNotHandled state

        SleepTask _ function ->
            -- TODO: Implement actual delays in tasks
            runTask maybeClientId state (function ())

        TimeNow gotTime ->
            gotTime (currentTime state) |> runTask maybeClientId state

        TimeHere gotTimeZone ->
            gotTimeZone Time.utc |> runTask maybeClientId state

        TimeGetZoneName getTimeZoneName ->
            getTimeZoneName (Time.Offset 0) |> runTask maybeClientId state

        GetViewport function ->
            (case maybeClientId of
                Just clientId ->
                    case SeqDict.get clientId state.frontends of
                        Just frontend ->
                            function
                                { scene =
                                    { width = toFloat frontend.windowSize.width
                                    , height = toFloat frontend.windowSize.height
                                    }
                                , viewport =
                                    { x = 0
                                    , y = 0
                                    , width = toFloat frontend.windowSize.width
                                    , height = toFloat frontend.windowSize.height
                                    }
                                }

                        Nothing ->
                            function { scene = { width = 1920, height = 1080 }, viewport = { x = 0, y = 0, width = 1920, height = 1080 } }

                Nothing ->
                    function { scene = { width = 1920, height = 1080 }, viewport = { x = 0, y = 0, width = 1920, height = 1080 } }
            )
                |> runTask maybeClientId state

        SetViewport _ _ function ->
            function () |> runTask maybeClientId state

        GetElement htmlId function ->
            getDomTask
                maybeClientId
                state
                htmlId
                function
                { scene = { width = 100, height = 100 }
                , viewport = { x = 0, y = 0, width = 100, height = 100 }
                , element = { x = 0, y = 0, width = 100, height = 100 }
                }

        FileToString file function ->
            case file of
                Effect.Internal.RealFile _ ->
                    function "" |> runTask maybeClientId state

                Effect.Internal.MockFile { content } ->
                    (case content of
                        Effect.Internal.StringFile a ->
                            a

                        Effect.Internal.BytesFile a ->
                            Bytes.Decode.decode (Bytes.Decode.string (Bytes.width a)) a
                                |> Maybe.withDefault ""
                    )
                        |> function
                        |> runTask maybeClientId state

        FileToBytes file function ->
            case file of
                Effect.Internal.RealFile _ ->
                    function (Bytes.Encode.encode (Bytes.Encode.sequence []))
                        |> runTask maybeClientId state

                Effect.Internal.MockFile { content } ->
                    (case content of
                        Effect.Internal.StringFile a ->
                            Bytes.Encode.encode (Bytes.Encode.string a)

                        Effect.Internal.BytesFile a ->
                            a
                    )
                        |> function
                        |> runTask maybeClientId state

        FileToUrl file function ->
            case file of
                Effect.Internal.RealFile _ ->
                    function "" |> runTask maybeClientId state

                Effect.Internal.MockFile { content } ->
                    (case content of
                        Effect.Internal.StringFile a ->
                            "data:*/*;base64," ++ Maybe.withDefault "" (Base64.fromString a)

                        Effect.Internal.BytesFile a ->
                            "data:*/*;base64," ++ Maybe.withDefault "" (Base64.fromBytes a)
                    )
                        |> function
                        |> runTask maybeClientId state

        Focus htmlId function ->
            getDomTask maybeClientId state htmlId function ()

        Blur htmlId function ->
            getDomTask maybeClientId state htmlId function ()

        GetViewportOf htmlId function ->
            getDomTask
                maybeClientId
                state
                htmlId
                function
                { scene = { width = 100, height = 100 }
                , viewport = { x = 0, y = 0, width = 100, height = 100 }
                }

        SetViewportOf htmlId _ _ function ->
            getDomTask maybeClientId state htmlId function ()

        LoadTexture _ url function ->
            let
                response : HttpResponse
                response =
                    state.handleHttpRequest
                        { currentRequest =
                            { requestedBy =
                                case maybeClientId of
                                    Just clientId ->
                                        RequestedByFrontend clientId

                                    Nothing ->
                                        RequestedByBackend
                            , method = "GET"
                            , url = url
                            , body = EmptyBody
                            , headers = []
                            , sentAt = currentTime state
                            , tracker = Nothing
                            }
                        , data = stateToData state
                        }
            in
            (case response of
                TextureHttpResponse _ texture ->
                    Ok texture

                _ ->
                    Err WebGLFix.Texture.LoadError
            )
                |> function
                |> runTask maybeClientId state

        RequestXrStart _ function ->
            function (Err Effect.Internal.NotSupported) |> runTask maybeClientId state

        RenderXrFrame _ function ->
            function
                (Ok
                    { transform = Mat4.identity
                    , views = []
                    , time =
                        currentTime state
                            |> Time.posixToMillis
                            |> toFloat
                    , boundary = Nothing
                    , inputs = []
                    }
                )
                |> runTask maybeClientId state

        EndXrSession function ->
            function () |> runTask maybeClientId state

        WebsocketCreateHandle url function ->
            let
                helper : { a | websockets : SeqDict Websocket.Connection WebsocketState } -> ( Task restriction x x, { a | websockets : SeqDict Websocket.Connection WebsocketState } )
                helper a =
                    let
                        websocketId : String
                        websocketId =
                            SeqDict.size a.websockets |> String.fromInt

                        connection : Websocket.Connection
                        connection =
                            Websocket.Connection websocketId url
                    in
                    ( function connection
                    , { a
                        | websockets =
                            SeqDict.insert
                                connection
                                { createdAt = currentTime state, closedAt = Nothing, dataSent = Array.empty }
                                a.websockets
                      }
                    )
            in
            case maybeClientId of
                Just clientId ->
                    case SeqDict.get clientId state.frontends of
                        Just frontend ->
                            let
                                ( task2, frontend2 ) =
                                    helper frontend
                            in
                            runTask
                                maybeClientId
                                { state | frontends = SeqDict.insert clientId frontend2 state.frontends }
                                task2

                        Nothing ->
                            function (Websocket.Connection "" url) |> runTask maybeClientId state

                Nothing ->
                    let
                        ( task2, state2 ) =
                            helper state
                    in
                    runTask maybeClientId state2 task2

        WebsocketSendString connection text2 function ->
            let
                helper : { a | websockets : SeqDict Websocket.Connection WebsocketState } -> ( Task restriction x x, { a | websockets : SeqDict Websocket.Connection WebsocketState } )
                helper a =
                    case SeqDict.get connection a.websockets of
                        Just websocketState ->
                            case websocketState.closedAt of
                                Just _ ->
                                    ( function (Err Websocket.ConnectionClosed), a )

                                Nothing ->
                                    ( function (Ok ())
                                    , { a
                                        | websockets =
                                            SeqDict.insert
                                                connection
                                                { websocketState
                                                    | dataSent =
                                                        Array.push
                                                            { sentAt = currentTime state, data = text2 }
                                                            websocketState.dataSent
                                                }
                                                a.websockets
                                      }
                                    )

                        Nothing ->
                            ( function (Err Websocket.ConnectionClosed), a )
            in
            case maybeClientId of
                Just clientId ->
                    case SeqDict.get clientId state.frontends of
                        Just frontend ->
                            let
                                ( task2, frontend2 ) =
                                    helper frontend
                            in
                            runTask
                                maybeClientId
                                { state | frontends = SeqDict.insert clientId frontend2 state.frontends }
                                task2

                        Nothing ->
                            function (Err Websocket.ConnectionClosed) |> runTask maybeClientId state

                Nothing ->
                    let
                        ( task2, state2 ) =
                            helper state
                    in
                    runTask maybeClientId state2 task2

        WebsocketClose connection function ->
            let
                helper : { a | websockets : SeqDict Websocket.Connection WebsocketState } -> { a | websockets : SeqDict Websocket.Connection WebsocketState }
                helper a =
                    { a
                        | websockets =
                            SeqDict.updateIfExists
                                connection
                                (\connectionState ->
                                    { connectionState
                                        | closedAt =
                                            Maybe.withDefault (currentTime state) connectionState.closedAt |> Just
                                    }
                                )
                                a.websockets
                    }
            in
            case maybeClientId of
                Just clientId ->
                    case SeqDict.get clientId state.frontends of
                        Just frontend ->
                            runTask
                                maybeClientId
                                { state | frontends = SeqDict.insert clientId (helper frontend) state.frontends }
                                (function ())

                        Nothing ->
                            function () |> runTask maybeClientId state

                Nothing ->
                    runTask maybeClientId (helper state) (function ())


handleHttpResponseWithTestError :
    Maybe ClientId
    -> HttpRequest
    -> Effect.Internal.HttpRequest a restriction x x
    -> (HttpRequest -> TestError)
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> ( State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, x )
handleHttpResponseWithTestError maybeClientId request httpRequest error state =
    runTask
        maybeClientId
        (addEvent
            (EffectFailedEvent maybeClientId HttpRequestFailed)
            (error request |> Just)
            { state | httpRequests = request :: state.httpRequests }
        )
        (httpRequest.onRequestComplete Http.NetworkError_)


{-| -}
getDomTask :
    Maybe ClientId
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> String
    -> (Result Effect.Internal.BrowserDomError value -> Task restriction x x)
    -> value
    -> ( State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, x )
getDomTask maybeClientId state htmlId function value =
    (case Maybe.andThen (\clientId -> SeqDict.get clientId state.frontends) maybeClientId of
        Just frontend ->
            state.frontendApp.view frontend.model
                |> .body
                |> Html.div []
                |> Test.Html.Query.fromHtml
                |> Test.Html.Query.has [ Test.Html.Selector.id htmlId ]
                |> Test.Runner.getFailureReason
                |> (\a ->
                        -- getFailureReason returns Nothing when the element was found
                        if a == Nothing then
                            Ok value

                        else
                            Effect.Internal.BrowserDomNotFound htmlId |> Err
                   )

        Nothing ->
            Effect.Internal.BrowserDomNotFound htmlId |> Err
    )
        |> function
        |> runTask maybeClientId state



-- Viewer


{-| -}
type Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    = Model
        { navigationKey : Browser.Navigation.Key
        , currentTest : Maybe (TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        , testResults : List (Result TestError ())
        , tests : Maybe (Result FileLoadError (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)))
        , windowSize : ( Int, Int )
        , onlyClient : Maybe OnlyClient
        , path : String
        , openAt : Maybe { testName : String, stepIndex : Int }
        , search : String
        , settings : LocalStorage
        }


{-| When every client is shown at once, each one is this same viewer in an iframe, showing just that client. This way each client gets a window that's really the size the test says it is, and its own ids and styles.
-}
type alias OnlyClient =
    { testIndex : Int, clientId : ClientId, stepIndex : Int }


{-| -}
type alias FileLoadError =
    { name : String
    , error : FileLoadErrorType
    }


{-| -}
type FileLoadErrorType
    = HttpError Http.Error
    | TextureError WebGLFix.Texture.Error


{-| -}
type alias TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel =
    { index : Int
    , testName : String
    , stepIndex : Int
    , diffWithIndex : Maybe Int
    , steps : Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    , precomputed : TestViewPrecomputed
    , timelineIndex : Int
    , showSteps : Bool
    , showTimeline : Bool
    , showModel : Bool
    , showChanges : Bool
    , showAllClients : Bool
    , showEveryStep : Bool
    , -- Nothing until you choose, so that each step starts with the one that says the most
      moment : Maybe Moment
    , -- Where the iframes started. From there we change their URL without reloading them.
      framesStartedAt : Int
    , collapsedFields : SeqDict (List PathNode) CollapsedField
    , -- Values are the start index for each collapsable group
      collapsedGroups : SeqSet Int
    , -- Where each person last clicked or typed
      pointers : SeqDict ClientId Pointer
    , noteSeen : Maybe NoteSeen
    , playing : Maybe Playing
    , speed : Float
    , -- Goes up every time playback waits for something, so we know which one to listen to
      playbackTurn : Int
    , timelineViewData : List ( CurrentTimeline, TimelineViewData toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
    }


{-| Data that doesn't change once a test is loaded, except that `foldedRanges` is empty (and the numbers are different) while every step is shown
-}
type alias TestViewPrecomputed =
    { collapsableGroupRanges : List CollapsableRange
    , timelines : Array CurrentTimeline
    , timelineNames : SeqDict CurrentTimeline String
    , notes : List Note
    , foldedRanges : List CollapsableRange
    , stepNumbers : Array Int
    }


{-| An explanation, and the steps that it's about.
-}
type alias Note =
    { startIndex : Int, endIndex : Int, title : String, why : String, at : NotePosition }


{-| Where the element is that the current note is about, in pixels of the client's own window. The note is placed by where it was `first`, and the arrow goes to where it is now, so that the note itself doesn't move around. `avoid` is everything that has been pressed since the note showed up.
-}
type alias NoteSeen =
    { startIndex : Int, first : Maybe Rect, latest : Maybe Rect, avoid : List ( ClientId, Rect ) }


type alias CollapsableRange =
    { name : String, startIndex : Int, endIndex : Int }


{-| Nothing covers your app in the viewer anymore, so there's no position to choose. This is only here so that code that mentions it keeps compiling.
-}
type OverlayPosition
    = Top
    | Bottom


{-| A tap and what it led to are the same step. This is which of the two we're looking at.
-}
type Moment
    = Before
    | After


{-| `wasHeld` and `isHeld` are for dragging: whether it's held down before and after the step. `x` and `y` are the tip of the pointer and `target` is what it's going to press, both in pixels of the client's own window.
-}
type alias Pointer =
    { stepIndex : Int, x : Float, y : Float, target : Rect, glideTime : Float, wasHeld : Bool, isHeld : Bool }


{-| `shown` is the step on everyone's screen, once we're past the moment before the step.
-}
type alias Playing =
    { phase : Phase, shown : Maybe Int }


type Phase
    = LookingForTarget
    | MovingPointer
    | Pressing
    | Typing
    | -- What the step led to, and what's left of it to show
      Flowing (List Int)
    | Resting


type Panel
    = StepsPanel
    | TimelinePanel
    | ModelPanel


{-| -}
type Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    = UrlClicked Browser.UrlRequest
    | UrlChanged Url
    | PressedViewTest Int
    | PressedBackToOverview
    | ShortPauseFinished
    | NoOp
    | GotFilesForTests (Result FileLoadError (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)))
    | PressedTogglePanel Panel
    | PressedShowChanges Bool
    | PressedStopComparing
    | PressedMoment Moment
    | PressedStep Int
    | PressedToggleGroup Int
    | PressedEscape
    | PressedShortcut String
    | TypedSearch String
    | UpdateUrl Int Int
    | FrameLoaded ClientId
    | PressedShowAllClients
    | PressedShowOneClient CurrentTimeline
    | PressedShowEveryStep Bool
    | PressedExpandField (List PathNode)
    | PressedCollapseField (List PathNode)
    | PressedArrowKey ArrowKey
    | GotWindowSize Int Int
    | PressedTimelineEvent MouseButton Float Float Float
    | PressedTimelineEvent2 MouseButton Float Float
    | PressedTimeline CurrentTimeline
    | PressedMainStep Int
    | PressedPlay
    | PressedSpeed
    | PlaybackContinues Int
    | GotNoteTarget { testIndex : Int, noteIndex : Int, stepIndex : Int } (Result () Rect)
    | GotTarget { testIndex : Int, stepIndex : Int, clientId : ClientId } (Result () Rect)


type MouseButton
    = LeftMouseButton
    | RightMouseButton


{-| -}
init :
    ()
    -> Url
    -> Browser.Navigation.Key
    ->
        ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
init _ url navigationKey =
    ( Model
        { navigationKey = navigationKey
        , currentTest = Nothing
        , testResults = []
        , tests = Nothing
        , windowSize = ( 1920, 1080 )
        , onlyClient = onlyClientFromUrl url
        , path = url.path
        , openAt = openAtFromUrl url
        , search = ""
        , settings = defaultSettings
        }
    , Cmd.batch
        [ Process.sleep 0 |> Task.perform (\() -> ShortPauseFinished)
        , Browser.Dom.getViewport
            |> Task.perform (\{ viewport } -> GotWindowSize (round viewport.width) (round viewport.height))
        ]
    )


onlyClientFromUrl : Url -> Maybe OnlyClient
onlyClientFromUrl url =
    Url.Parser.parse
        (Url.Parser.query
            (Url.Parser.Query.map2
                (Maybe.map2
                    (\testIndex clientId ->
                        { testIndex = testIndex
                        , clientId = Effect.Lamdera.clientIdFromString clientId
                        , stepIndex = Maybe.andThen String.toInt url.fragment |> Maybe.withDefault 0
                        }
                    )
                )
                (Url.Parser.Query.int "program-test-index")
                (Url.Parser.Query.string "program-test-client")
            )
        )
        { url | path = "" }
        |> Maybe.andThen identity


{-| The step goes in the fragment so that changing it doesn't reload the iframe.
-}
onlyClientToUrl : OnlyClient -> String
onlyClientToUrl { testIndex, clientId, stepIndex } =
    "?program-test-index="
        ++ String.fromInt testIndex
        ++ "&program-test-client="
        ++ Url.percentEncode (Effect.Lamdera.clientIdToString clientId)
        ++ "#"
        ++ String.fromInt stepIndex


{-| A link to a step in a test, so you can reload the page or show it to somebody else.
-}
openAtFromUrl : Url -> Maybe { testName : String, stepIndex : Int }
openAtFromUrl url =
    Url.Parser.parse
        (Url.Parser.query
            (Url.Parser.Query.map2
                (\testName stepIndex ->
                    Maybe.map (\testName2 -> { testName = testName2, stepIndex = Maybe.withDefault 0 stepIndex }) testName
                )
                (Url.Parser.Query.string "program-test")
                (Url.Parser.Query.int "program-test-step")
            )
        )
        { url | path = "" }
        |> Maybe.andThen identity


openAtToUrl : { testName : String, stepIndex : Int } -> String
openAtToUrl { testName, stepIndex } =
    "?program-test=" ++ Url.percentEncode testName ++ "&program-test-step=" ++ String.fromInt stepIndex


updateTimelineViewData :
    TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
updateTimelineViewData test =
    let
        collapsedRanges2 =
            collapsedRanges test.collapsedGroups test.precomputed
    in
    { test
        | timelineViewData =
            Array.foldl
                (addTimelineEvent test collapsedRanges2)
                { columnIndex = 0, dict = SeqDict.singleton BackendTimeline { events = [], columnStart = 0, columnEnd = 0, rowIndex = 0 } }
                test.steps
                |> .dict
                |> SeqDict.toList
    }


viewTest :
    EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Int
    -> LocalStorage
    -> Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    ->
        ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
viewTest test index settings (Model model) =
    let
        state : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        state =
            instructionsToState test

        timelines : Array CurrentTimeline
        timelines =
            getTimelines2 state.history

        foldedRanges : List CollapsableRange
        foldedRanges =
            if settings.showEveryStep then
                []

            else
                mainStepRanges state.history

        stepIndex2 : Int
        stepIndex2 =
            clamp 0 (Array.length state.history - 1) settings.stepIndex |> foldedInto foldedRanges

        collapsableGroupRanges : List CollapsableRange
        collapsableGroupRanges =
            Array.foldl
                (\event ( index2, stack, groups ) ->
                    case event.eventType of
                        CollapsableGroupStart _ _ ->
                            ( index2 + 1, index2 :: stack, groups )

                        CollapsableGroupEnd name ->
                            case stack of
                                head :: rest ->
                                    ( index2 + 1, rest, { name = name, startIndex = head, endIndex = index2 } :: groups )

                                [] ->
                                    ( index2 + 1, stack, groups )

                        _ ->
                            ( index2 + 1, stack, groups )
                )
                ( 0, [], [] )
                state.history
                |> (\( _, _, groups ) -> groups)

        notes : List Note
        notes =
            List.filterMap
                (\{ startIndex, endIndex } ->
                    case Array.get startIndex state.history |> Maybe.map .eventType of
                        Just (CollapsableGroupStart _ (Just { title, why, at })) ->
                            Just { startIndex = startIndex, endIndex = endIndex, title = title, why = why, at = at }

                        _ ->
                            Nothing
                )
                collapsableGroupRanges

        expandedCollapsableGroups3 : SeqDict String (Nonempty Bool)
        expandedCollapsableGroups3 =
            List.foldl
                (\group2 dict ->
                    SeqDict.update
                        group2.name
                        (\maybe ->
                            case maybe of
                                Just list ->
                                    List.Nonempty.cons group2.isCollapsed list |> Just

                                Nothing ->
                                    Nonempty group2.isCollapsed [] |> Just
                        )
                        dict
                )
                SeqDict.empty
                settings.collapsableGroups
                |> SeqDict.map (\_ list -> List.Nonempty.reverse list)

        currentTest : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        currentTest =
            { index = index
            , testName = state.testName
            , steps = state.history
            , precomputed =
                { timelines = timelines
                , timelineNames = timelineNames timelines state.history
                , collapsableGroupRanges = collapsableGroupRanges
                , notes = notes
                , foldedRanges = foldedRanges
                , stepNumbers = stepNumbers foldedRanges state.history
                }
            , timelineIndex = clamp 0 (Array.length timelines - 1) settings.timelineIndex
            , stepIndex = stepIndex2
            , diffWithIndex = settings.diffWithIndex
            , showSteps = settings.showSteps
            , showTimeline = settings.showTimeline
            , showModel = settings.showModel
            , showChanges = settings.showChanges
            , showAllClients = settings.showAllClients
            , showEveryStep = settings.showEveryStep
            , moment = Nothing
            , framesStartedAt = stepIndex2
            , collapsedGroups =
                List.foldl
                    (\range ( expanded, set ) ->
                        case SeqDict.get range.name expanded of
                            Just (Nonempty isCollapsed rest) ->
                                ( case List.Nonempty.fromList rest of
                                    Just nonempty ->
                                        SeqDict.insert range.name nonempty expanded

                                    Nothing ->
                                        SeqDict.remove range.name expanded
                                , if isCollapsed then
                                    SeqSet.insert range.startIndex set

                                  else
                                    set
                                )

                            Nothing ->
                                ( expanded
                                , if List.any (\note -> note.startIndex == range.startIndex) notes then
                                    -- You'd miss what it explains
                                    set

                                  else
                                    SeqSet.insert range.startIndex set
                                )
                    )
                    ( expandedCollapsableGroups3, SeqSet.empty )
                    collapsableGroupRanges
                    |> Tuple.second
                    |> SeqSet.filter
                        (\startIndex ->
                            -- Don't hide the step that we're opening the test at
                            List.any
                                (\range -> range.startIndex == startIndex && startIndex < stepIndex2 && stepIndex2 <= range.endIndex)
                                collapsableGroupRanges
                                |> not
                        )
            , collapsedFields = SeqDict.empty
            , pointers = SeqDict.empty
            , noteSeen = Nothing
            , playing = Nothing
            , speed = 1
            , playbackTurn = 0
            , timelineViewData = []
            }
    in
    ( { model | currentTest = updateTimelineViewData currentTest |> Just } |> Model
    , Cmd.batch
        [ Browser.Dom.getViewportOf timelineContainerId
            |> Task.andThen
                (\{ viewport } ->
                    let
                        stepIndex3 : Int
                        stepIndex3 =
                            adjustColumnIndex
                                (collapsedRanges currentTest.collapsedGroups currentTest.precomputed)
                                stepIndex2
                    in
                    Browser.Dom.setViewportOf
                        timelineContainerId
                        (toFloat stepIndex3 * timelineColumnWidth + viewport.width / -2)
                        0
                )
            |> Task.attempt (\_ -> NoOp)
        , scrollToStep currentTest
        , updateUrl currentTest
        ]
    )


{-| -}
update :
    ViewerWith (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    -> Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    ->
        ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
update config msg model =
    let
        ( model2, cmd ) =
            updateHelper config msg model |> checkCachedElmValue
    in
    ( model2, Cmd.batch [ cmd, moveFrames model model2, lookForTarget model model2 ] )


{-| Get the iframes to show the step that we're at now.
-}
moveFrames :
    Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
moveFrames (Model before) (Model after) =
    case ( after.onlyClient, after.currentTest ) of
        ( Nothing, Just currentTest ) ->
            let
                stepIndex : Int
                stepIndex =
                    shownStepIndex currentTest
            in
            if Maybe.map shownStepIndex before.currentTest == Just stepIndex then
                Cmd.none

            else
                List.map (moveFrame stepIndex) (clientsInTest currentTest) |> Cmd.batch

        _ ->
            Cmd.none


moveFrame : Int -> ClientId -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
moveFrame stepIndex clientId =
    Effect.ViewerFrame.setFragment { iframeId = frameId clientId, stepIndex = stepIndex }
        |> Task.perform (\() -> NoOp)


{-| When we get to the moment before someone does something, see where on their screen it is so that the pointer can go there.
-}
lookForTarget :
    Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
lookForTarget (Model before) (Model after) =
    let
        isNew : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
        isNew currentTest =
            case before.currentTest of
                Just previous ->
                    (shownStepIndex previous /= shownStepIndex currentTest)
                        || not (isBeforeStep previous)
                        || (isLookingForTarget currentTest && not (isLookingForTarget previous))

                Nothing ->
                    True
    in
    case ( after.onlyClient, after.currentTest ) of
        ( Nothing, Just currentTest ) ->
            Cmd.batch
                [ if isBeforeStep currentTest && isNew currentTest then
                    locateTarget currentTest

                  else
                    Cmd.none
                , if
                    (Maybe.map .index before.currentTest /= Just currentTest.index)
                        || (Maybe.map shownStepIndex before.currentTest /= Just (shownStepIndex currentTest))
                        || (Maybe.andThen currentNote before.currentTest /= currentNote currentTest)
                  then
                    locateNote currentTest

                  else
                    Cmd.none
                ]

        _ ->
            Cmd.none


locateTarget : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
locateTarget currentTest =
    let
        stepIndex : Int
        stepIndex =
            visibleStepIndex currentTest
    in
    case Array.get stepIndex currentTest.steps |> Maybe.andThen gestureInStep of
        Just { clientId, target } ->
            Effect.ViewerFrame.locate { iframeId = frameId clientId, stepIndex = stepIndex } target
                |> Task.attempt (GotTarget { testIndex = currentTest.index, stepIndex = stepIndex, clientId = clientId })

        Nothing ->
            Cmd.none


{-| The innermost explanation that the current step is in.
-}
currentNote : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Maybe Note
currentNote currentTest =
    let
        stepIndex : Int
        stepIndex =
            visibleStepIndex currentTest
    in
    List.filter (\note -> note.startIndex <= stepIndex && stepIndex <= note.endIndex) currentTest.precomputed.notes
        |> List.sortBy (\note -> negate note.startIndex)
        |> List.head


{-| What we know about the current note, unless that's about another note.
-}
noteSeenNow : Note -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Maybe NoteSeen
noteSeenNow note currentTest =
    case currentTest.noteSeen of
        Just seen ->
            if seen.startIndex == note.startIndex then
                Just seen

            else
                Nothing

        Nothing ->
            Nothing


{-| See where the element is that the current note is about. The pointer goes first: what's about to be pressed has to be on the screen.
-}
locateNote : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
locateNote currentTest =
    case currentNote currentTest of
        Just note ->
            case note.at of
                Beside clientId htmlId ->
                    let
                        shownIndex : Int
                        shownIndex =
                            shownStepIndex currentTest
                    in
                    Effect.ViewerFrame.locate
                        { iframeId = frameId clientId, stepIndex = shownIndex }
                        (if isBeforeStep currentTest || (noteSeenNow note currentTest |> Maybe.andThen .first) /= Nothing then
                            Unmoved (Effect.Browser.Dom.idToString htmlId)

                         else
                            Element (Effect.Browser.Dom.idToString htmlId)
                        )
                        |> Task.attempt (GotNoteTarget { testIndex = currentTest.index, noteIndex = note.startIndex, stepIndex = shownIndex })

                Caption ->
                    Cmd.none

        Nothing ->
            Cmd.none


gotNoteTarget : Maybe Rect -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
gotNoteTarget maybeRect currentTest =
    case currentNote currentTest of
        Just note ->
            let
                onScreen : Maybe Rect
                onScreen =
                    case ( maybeRect, note.at ) of
                        ( Just rect, Beside clientId _ ) ->
                            Array.get (shownStepIndex currentTest) currentTest.steps
                                |> Maybe.andThen (\step -> SeqDict.get clientId step.frontends)
                                |> Maybe.andThen (\{ windowSize } -> cropTo windowSize rect)

                        _ ->
                            Nothing

                seen : NoteSeen
                seen =
                    noteSeenNow note currentTest
                        |> Maybe.withDefault { startIndex = note.startIndex, first = Nothing, latest = Nothing, avoid = [] }
            in
            { currentTest
                | noteSeen =
                    Just
                        { seen
                            | first =
                                if seen.first == Nothing then
                                    onScreen

                                else
                                    seen.first
                            , latest = onScreen
                        }
            }

        Nothing ->
            currentTest


isBesideClient : ClientId -> NotePosition -> Bool
isBesideClient clientId position =
    case position of
        Beside clientId2 _ ->
            clientId == clientId2

        Caption ->
            False


{-| The part of it that's on the screen.
-}
cropTo : { width : Int, height : Int } -> Rect -> Maybe Rect
cropTo window rect =
    let
        x : Float
        x =
            max 0 rect.x

        y : Float
        y =
            max 0 rect.y

        width : Float
        width =
            min (toFloat window.width) (rect.x + rect.width) - x

        height : Float
        height =
            min (toFloat window.height) (rect.y + rect.height) - y
    in
    if width > 0 && height > 0 then
        Just { x = x, y = y, width = width, height = height }

    else
        Nothing


isLookingForTarget : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
isLookingForTarget currentTest =
    Maybe.map .phase currentTest.playing == Just LookingForTarget


isBeforeStep : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
isBeforeStep currentTest =
    case Array.get (visibleStepIndex currentTest) currentTest.steps of
        Just step ->
            shownMoment step currentTest == Before && Maybe.andThen .shown currentTest.playing == Nothing

        Nothing ->
            False


frameId : ClientId -> String
frameId clientId =
    "e2e-frame-" ++ Effect.Lamdera.clientIdToString clientId


updateHelper :
    ViewerWith (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    -> Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    ->
        ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
updateHelper config msg (Model model) =
    case msg of
        UrlClicked urlRequest ->
            case urlRequest of
                Browser.Internal _ ->
                    ( Model model, Cmd.none )

                Browser.External url ->
                    ( Model model, Browser.Navigation.load url )

        UrlChanged url ->
            case ( model.onlyClient, onlyClientFromUrl url ) of
                ( Just _, Just onlyClient ) ->
                    updateCurrentTest
                        (\currentTest ->
                            ( { currentTest | stepIndex = onlyClient.stepIndex }, Cmd.none )
                        )
                        (Model { model | onlyClient = Just onlyClient })

                _ ->
                    ( Model model, Cmd.none )

        PressedViewTest index ->
            case model.tests of
                Just (Err _) ->
                    ( Model model, Cmd.none )

                Just (Ok tests) ->
                    case getAt index (flattenEndToEndTestGroup tests) of
                        Just test ->
                            let
                                settings : LocalStorage
                                settings =
                                    model.settings

                                steps : Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
                                steps =
                                    instructionsToState test |> .history

                                stepIndex : Int
                                stepIndex =
                                    firstInterestingStep steps

                                settings2 : LocalStorage
                                settings2 =
                                    { settings
                                        | testName = getTestName test
                                        , stepIndex = stepIndex
                                        , timelineIndex =
                                            case Array.get stepIndex steps of
                                                Just step ->
                                                    arrayFindIndex
                                                        (eventTypeToTimelineType step.eventType)
                                                        (getTimelines2 steps)
                                                        |> Maybe.withDefault 0

                                                Nothing ->
                                                    0
                                        , collapsableGroups = []
                                        , diffWithIndex = Nothing
                                    }

                                ( model2, cmds ) =
                                    viewTest test index settings2 (Model model)
                            in
                            ( model2, Cmd.batch [ writeLocalStorage settings2, cmds ] )

                        Nothing ->
                            ( Model model, Cmd.none )

                Nothing ->
                    ( Model model, Cmd.none )

        NoOp ->
            ( Model model, Cmd.none )

        PressedBackToOverview ->
            let
                model2 =
                    { model
                        | currentTest = Nothing
                        , openAt = Nothing
                        , settings =
                            case model.currentTest of
                                Just currentTest ->
                                    testToSettings currentTest

                                Nothing ->
                                    model.settings
                    }

                leaveTest : Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
                leaveTest =
                    Cmd.batch
                        [ Lamdera.Debug.debugD currentTestLocalStorage
                        , Browser.Navigation.replaceUrl model.navigationKey model.path
                        ]
            in
            case model2.tests of
                Just (Ok tests) ->
                    runTests tests (Model model2)
                        |> Tuple.mapSecond
                            (\cmd ->
                                Cmd.batch [ leaveTest, cmd ]
                            )

                _ ->
                    ( Model model2, leaveTest )

        ShortPauseFinished ->
            ( Model model, Task.attempt GotFilesForTests config.cmds )

        GotFilesForTests result ->
            case result of
                Ok tests ->
                    case model.onlyClient of
                        Just { testIndex, stepIndex } ->
                            case getAt testIndex (flattenEndToEndTestGroup tests) of
                                Just test ->
                                    viewTest
                                        test
                                        testIndex
                                        { defaultSettings | stepIndex = stepIndex, showAllClients = False, showEveryStep = True }
                                        (Model { model | tests = Just (Ok tests) })

                                Nothing ->
                                    ( Model { model | tests = Just (Ok tests) }, Cmd.none )

                        Nothing ->
                            let
                                maybeModelAndCmd :
                                    Maybe
                                        ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                                        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
                                        )
                                maybeModelAndCmd =
                                    List.indexedMap
                                        (\testIndex test ->
                                            if Maybe.map .testName settings == Just (getTestName test) then
                                                Maybe.map (\settings2 -> viewTest test testIndex settings2 (Model model)) settings

                                            else
                                                Nothing
                                        )
                                        (flattenEndToEndTestGroup tests)
                                        |> List.filterMap identity
                                        |> List.head

                                stored : Maybe LocalStorage
                                stored =
                                    Lamdera.Debug.debugR currentTestLocalStorage { data = "" }
                                        |> Maybe.withDefault { data = "" }
                                        |> .data
                                        |> Json.Decode.decodeString localStorageDecoder
                                        |> Result.toMaybe

                                settings : Maybe LocalStorage
                                settings =
                                    case ( model.openAt, stored ) of
                                        ( Just { testName, stepIndex }, Just stored2 ) ->
                                            if stored2.testName == testName then
                                                Just { stored2 | stepIndex = stepIndex }

                                            else
                                                Just { defaultSettings | testName = testName, stepIndex = stepIndex }

                                        ( Just { testName, stepIndex }, Nothing ) ->
                                            Just { defaultSettings | testName = testName, stepIndex = stepIndex }

                                        ( Nothing, _ ) ->
                                            stored
                            in
                            case maybeModelAndCmd of
                                Just ( Model model2, cmd ) ->
                                    ( Model { model2 | tests = Just (Ok tests), openAt = Nothing }, cmd )

                                Nothing ->
                                    runTests tests (Model model)

                Err error ->
                    ( Model { model | tests = Just (Err error) }, Cmd.none )

        PressedTogglePanel panel ->
            updateCurrentTest
                (\currentTest ->
                    let
                        currentTest2 =
                            case panel of
                                StepsPanel ->
                                    { currentTest | showSteps = not currentTest.showSteps }

                                TimelinePanel ->
                                    { currentTest | showTimeline = not currentTest.showTimeline }

                                ModelPanel ->
                                    { currentTest | showModel = not currentTest.showModel }
                    in
                    ( currentTest2, Cmd.batch [ testToLocalStorage currentTest2, scrollToStep currentTest2 ] )
                )
                (Model model)

        PressedShowChanges showChanges ->
            updateCurrentTest
                (\currentTest ->
                    let
                        currentTest2 =
                            { currentTest | showChanges = showChanges }
                    in
                    ( currentTest2, testToLocalStorage currentTest2 )
                )
                (Model model)

        PressedStopComparing ->
            updateCurrentTest
                (\currentTest ->
                    let
                        currentTest2 =
                            { currentTest | diffWithIndex = Nothing }
                    in
                    ( currentTest2, testToLocalStorage currentTest2 )
                )
                (Model model)

        PressedMoment moment ->
            updateCurrentTest (\currentTest -> ( { currentTest | moment = Just moment, playing = Nothing }, Cmd.none )) (Model model)

        PressedPlay ->
            updateCurrentTest pressPlay (Model model)

        PressedSpeed ->
            updateCurrentTest
                (\currentTest -> ( { currentTest | speed = Effect.Playback.nextSpeed currentTest.speed }, Cmd.none ))
                (Model model)

        PlaybackContinues turn ->
            updateCurrentTest
                (\currentTest ->
                    if turn == currentTest.playbackTurn then
                        continuePlaying currentTest

                    else
                        ( currentTest, Cmd.none )
                )
                (Model model)

        GotTarget { testIndex, stepIndex, clientId } result ->
            updateCurrentTest
                (\currentTest ->
                    if currentTest.index == testIndex && visibleStepIndex currentTest == stepIndex then
                        gotTarget (Tuple.first model.windowSize) clientId (Result.toMaybe result) currentTest

                    else
                        ( currentTest, Cmd.none )
                )
                (Model model)

        GotNoteTarget { testIndex, noteIndex, stepIndex } result ->
            updateCurrentTest
                (\currentTest ->
                    ( if
                        (currentTest.index == testIndex)
                            && (Maybe.map .startIndex (currentNote currentTest) == Just noteIndex)
                            && (shownStepIndex currentTest == stepIndex)
                      then
                        gotNoteTarget (Result.toMaybe result) currentTest

                      else
                        currentTest
                    , Cmd.none
                    )
                )
                (Model model)

        PressedMainStep direction ->
            updateCurrentTest
                (\currentTest ->
                    case nextMainStep direction currentTest of
                        Just stepIndex ->
                            stepTo True stepIndex currentTest

                        Nothing ->
                            ( currentTest, Cmd.none )
                )
                (Model model)

        PressedStep stepIndex ->
            updateCurrentTest (stepTo True stepIndex) (Model model)

        PressedToggleGroup startIndex ->
            updateCurrentTest
                (\currentTest ->
                    let
                        currentTest2 =
                            toggleGroup startIndex currentTest
                    in
                    ( currentTest2, testToLocalStorage currentTest2 )
                )
                (Model model)

        PressedEscape ->
            case model.currentTest of
                Just _ ->
                    ( Model model, Task.perform (\() -> PressedBackToOverview) (Task.succeed ()) )

                Nothing ->
                    ( Model { model | search = "" }, Cmd.none )

        FrameLoaded clientId ->
            ( Model model
            , case model.currentTest of
                Just currentTest ->
                    Cmd.batch
                        [ moveFrame (shownStepIndex currentTest) clientId
                        , if isBeforeStep currentTest && actingClient currentTest == Just clientId then
                            locateTarget currentTest

                          else
                            Cmd.none
                        , if Maybe.map .at (currentNote currentTest) |> Maybe.map (isBesideClient clientId) |> Maybe.withDefault False then
                            locateNote currentTest

                          else
                            Cmd.none
                        ]

                Nothing ->
                    Cmd.none
            )

        PressedShortcut key ->
            case model.currentTest of
                Just currentTest ->
                    case key of
                        "s" ->
                            updateHelper config (PressedTogglePanel StepsPanel) (Model model)

                        "t" ->
                            updateHelper config (PressedTogglePanel TimelinePanel) (Model model)

                        "m" ->
                            updateHelper config (PressedTogglePanel ModelPanel) (Model model)

                        "e" ->
                            updateHelper config (PressedShowEveryStep (not currentTest.showEveryStep)) (Model model)

                        "p" ->
                            updateHelper config PressedPlay (Model model)

                        " " ->
                            updateHelper config PressedPlay (Model model)

                        "b" ->
                            case Array.get (visibleStepIndex currentTest) currentTest.steps |> Maybe.map (\step -> shownMoment step currentTest) of
                                Just After ->
                                    updateHelper config (PressedMoment Before) (Model model)

                                _ ->
                                    updateHelper config (PressedMoment After) (Model model)

                        _ ->
                            ( Model model, Cmd.none )

                Nothing ->
                    ( Model model, Cmd.none )

        TypedSearch search ->
            ( Model { model | search = search }, Cmd.none )

        UpdateUrl testIndex stepIndex ->
            ( Model model
            , case ( model.onlyClient, model.currentTest ) of
                ( Nothing, Just currentTest ) ->
                    if currentTest.index == testIndex && currentTest.stepIndex == stepIndex then
                        Browser.Navigation.replaceUrl
                            model.navigationKey
                            (model.path ++ openAtToUrl { testName = currentTest.testName, stepIndex = stepIndex })

                    else
                        Cmd.none

                _ ->
                    Cmd.none
            )

        PressedShowAllClients ->
            updateCurrentTest
                (\currentTest ->
                    let
                        currentTest2 =
                            { currentTest | showAllClients = True }
                    in
                    ( currentTest2, testToLocalStorage currentTest2 )
                )
                (Model model)

        PressedShowEveryStep showEveryStep ->
            updateCurrentTest
                (\currentTest ->
                    let
                        precomputed : TestViewPrecomputed
                        precomputed =
                            currentTest.precomputed

                        foldedRanges : List CollapsableRange
                        foldedRanges =
                            if showEveryStep then
                                []

                            else
                                mainStepRanges currentTest.steps
                    in
                    { currentTest
                        | showEveryStep = showEveryStep
                        , diffWithIndex = Nothing
                        , precomputed =
                            { precomputed
                                | foldedRanges = foldedRanges
                                , stepNumbers = stepNumbers foldedRanges currentTest.steps
                            }
                    }
                        |> updateTimelineViewData
                        |> stepTo True (foldedInto foldedRanges currentTest.stepIndex)
                )
                (Model model)

        PressedShowOneClient timeline ->
            updateCurrentTest
                (\currentTest ->
                    let
                        currentTest2 =
                            { currentTest
                                | showAllClients = False
                                , timelineIndex =
                                    arrayFindIndex timeline currentTest.precomputed.timelines
                                        |> Maybe.withDefault currentTest.timelineIndex
                            }
                    in
                    ( currentTest2, testToLocalStorage currentTest2 )
                )
                (Model model)

        PressedExpandField pathNodes ->
            updateCurrentTest
                (\currentTest ->
                    ( { currentTest
                        | collapsedFields =
                            SeqDict.insert
                                pathNodes
                                FieldIsExpanded
                                currentTest.collapsedFields
                      }
                    , Cmd.none
                    )
                )
                (Model model)

        PressedCollapseField pathNodes ->
            updateCurrentTest
                (\currentTest ->
                    ( { currentTest
                        | collapsedFields = SeqDict.insert pathNodes FieldIsCollapsed currentTest.collapsedFields
                      }
                    , Cmd.none
                    )
                )
                (Model model)

        PressedArrowKey arrowKey ->
            updateCurrentTest
                (\currentTest ->
                    case arrowKey of
                        ArrowRight ->
                            case nextStep 1 currentTest of
                                Just nextIndex ->
                                    stepTo True nextIndex currentTest

                                Nothing ->
                                    ( currentTest, Cmd.none )

                        ArrowLeft ->
                            case nextStep -1 currentTest of
                                Just previousIndex ->
                                    stepTo True previousIndex currentTest

                                Nothing ->
                                    ( currentTest, Cmd.none )

                        ArrowUp ->
                            let
                                timelineIndex =
                                    currentTest.timelineIndex - 1 |> max 0

                                currentTest2 =
                                    { currentTest | timelineIndex = timelineIndex, diffWithIndex = Nothing }
                            in
                            ( currentTest2, testToLocalStorage currentTest2 )

                        ArrowDown ->
                            let
                                timelineIndex =
                                    currentTest.timelineIndex + 1 |> min (Array.length currentTest.precomputed.timelines - 1)

                                currentTest2 =
                                    { currentTest | timelineIndex = timelineIndex, diffWithIndex = Nothing }
                            in
                            ( currentTest2, testToLocalStorage currentTest2 )
                )
                (Model model)

        GotWindowSize width height ->
            ( Model { model | windowSize = ( width, height ) }
            , case model.currentTest of
                Just currentTest ->
                    scrollToStep currentTest

                Nothing ->
                    Cmd.none
            )

        PressedTimelineEvent mouseButton mouseX mouseY scrollLeft ->
            ( Model model
            , Browser.Dom.getElement timelineContainerId
                |> Task.attempt
                    (\result ->
                        case result of
                            Ok { element } ->
                                PressedTimelineEvent2
                                    mouseButton
                                    (mouseX - element.x + scrollLeft)
                                    (mouseY - element.y)

                            Err _ ->
                                NoOp
                    )
            )

        PressedTimelineEvent2 mouseButton mouseX _ ->
            updateCurrentTest
                (\test ->
                    let
                        collapsedRanges2 : List CollapsableRange
                        collapsedRanges2 =
                            collapsedRanges test.collapsedGroups test.precomputed
                                |> List.sortBy .startIndex

                        stepIndex : Int
                        stepIndex =
                            List.foldl
                                (\range stepIndex2 ->
                                    if stepIndex2 > range.startIndex then
                                        stepIndex2 + range.endIndex - range.startIndex

                                    else
                                        stepIndex2
                                )
                                (floor (mouseX / timelineColumnWidth))
                                collapsedRanges2
                    in
                    case mouseButton of
                        LeftMouseButton ->
                            case
                                List.filter
                                    (\range -> range.startIndex == stepIndex || range.endIndex == stepIndex)
                                    test.precomputed.collapsableGroupRanges
                            of
                                head :: _ ->
                                    let
                                        test2 : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                                        test2 =
                                            toggleGroup head.startIndex test
                                    in
                                    ( test2, testToLocalStorage test2 )

                                [] ->
                                    stepTo False stepIndex { test | diffWithIndex = Nothing }

                        RightMouseButton ->
                            let
                                diffWithIndex : Maybe Int
                                diffWithIndex =
                                    case currentTimeline test.timelineIndex test.precomputed.timelines of
                                        FrontendTimeline _ ->
                                            previousFrontendTimelineStep (stepIndex + 1) test.steps

                                        BackendTimeline ->
                                            case
                                                previousTimelineStep
                                                    False
                                                    True
                                                    (stepIndex + 1)
                                                    BackendTimeline
                                                    test.steps
                                                    test.collapsedGroups
                                                    test.precomputed
                                            of
                                                Just ( stepIndex2, _ ) ->
                                                    Just stepIndex2

                                                Nothing ->
                                                    Nothing

                                test2 =
                                    { test
                                        | diffWithIndex =
                                            if diffWithIndex == Just (visibleStepIndex test) then
                                                Nothing

                                            else
                                                diffWithIndex
                                    }
                            in
                            ( test2, testToLocalStorage test2 )
                )
                (Model model)

        PressedTimeline timelineType ->
            updateCurrentTest
                (\currentTest ->
                    case arrayFindIndex timelineType currentTest.precomputed.timelines of
                        Just timelineIndex ->
                            ( { currentTest | timelineIndex = timelineIndex }, Cmd.none )

                        Nothing ->
                            ( currentTest, Cmd.none )
                )
                (Model model)


flattenEndToEndTestGroup :
    List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> List (EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
flattenEndToEndTestGroup tests =
    List.concatMap
        (\testGroup2 ->
            case testGroup2 of
                EndToEndTest test ->
                    [ test ]

                EndToEndTestGroup _ tests2 ->
                    flattenEndToEndTestGroup tests2
        )
        tests


runTests :
    List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    ->
        ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
runTests tests (Model model) =
    case getAt (List.length model.testResults) (flattenEndToEndTestGroup tests) of
        Just test ->
            ( Model
                { model
                    | testResults =
                        model.testResults
                            ++ [ case instructionsToState test |> .testErrors of
                                    firstError :: _ ->
                                        Err firstError

                                    [] ->
                                        Ok ()
                               ]
                    , tests = Just (Ok tests)
                }
            , Process.sleep 0 |> Task.perform (\() -> GotFilesForTests (Ok tests))
            )

        Nothing ->
            ( Model { model | tests = Just (Ok tests) }, Cmd.none )


{-| -}
type CurrentTimeline
    = BackendTimeline
    | FrontendTimeline ClientId


{-| -}
arrayFindIndex : a -> Array a -> Maybe Int
arrayFindIndex itemA array =
    Array.foldl
        (\itemB ( index, found ) ->
            if found then
                ( index, found )

            else if itemB == itemA then
                ( index, True )

            else
                ( index + 1, False )
        )
        ( 0, False )
        array
        |> (\( index, found ) ->
                if found then
                    Just index

                else
                    Nothing
           )


currentTestLocalStorage : String
currentTestLocalStorage =
    "current-test"


type alias LocalStorage =
    { testName : String
    , stepIndex : Int
    , timelineIndex : Int
    , collapsableGroups : List { name : String, isCollapsed : Bool }
    , showSteps : Bool
    , showTimeline : Bool
    , showModel : Bool
    , showChanges : Bool
    , showAllClients : Bool
    , showEveryStep : Bool
    , diffWithIndex : Maybe Int
    }


defaultSettings : LocalStorage
defaultSettings =
    { testName = ""
    , stepIndex = 0
    , timelineIndex = 0
    , collapsableGroups = []
    , showSteps = True
    , showTimeline = True
    , showModel = False
    , showChanges = True
    , showAllClients = True
    , showEveryStep = False
    , diffWithIndex = Nothing
    }


encodeLocalStorage : LocalStorage -> Json.Encode.Value
encodeLocalStorage localStorage =
    Json.Encode.object
        [ ( "testName", Json.Encode.string localStorage.testName )
        , ( "stepIndex", Json.Encode.int localStorage.stepIndex )
        , ( "timelineIndex", Json.Encode.int localStorage.timelineIndex )
        , ( "collapsableGroups"
          , Json.Encode.list
                (\a ->
                    Json.Encode.object
                        [ ( "name", Json.Encode.string a.name )
                        , ( "isCollapsed", Json.Encode.bool a.isCollapsed )
                        ]
                )
                localStorage.collapsableGroups
          )
        , ( "showSteps", Json.Encode.bool localStorage.showSteps )
        , ( "showTimeline", Json.Encode.bool localStorage.showTimeline )
        , ( "showModel", Json.Encode.bool localStorage.showModel )
        , ( "showChanges", Json.Encode.bool localStorage.showChanges )
        , ( "showAllClients", Json.Encode.bool localStorage.showAllClients )
        , ( "showEveryStep", Json.Encode.bool localStorage.showEveryStep )
        , ( "diffWithIndex"
          , case localStorage.diffWithIndex of
                Just index ->
                    Json.Encode.int index

                Nothing ->
                    Json.Encode.null
          )
        ]


localStorageDecoder : Json.Decode.Decoder LocalStorage
localStorageDecoder =
    let
        -- Someone who updates this package still has what the older version stored
        boolOr : Bool -> String -> Json.Decode.Decoder Bool
        boolOr default name =
            Json.Decode.oneOf [ Json.Decode.field name Json.Decode.bool, Json.Decode.succeed default ]
    in
    Json.Decode.map5
        (\settings ( showSteps, showTimeline ) ( showModel, showChanges ) ( showAllClients, showEveryStep ) diffWithIndex ->
            { settings
                | showSteps = showSteps
                , showTimeline = showTimeline
                , showModel = showModel
                , showChanges = showChanges
                , showAllClients = showAllClients
                , showEveryStep = showEveryStep
                , diffWithIndex = diffWithIndex
            }
        )
        (Json.Decode.map4
            (\testName stepIndex timelineIndex collapsableGroups ->
                { defaultSettings
                    | testName = testName
                    , stepIndex = stepIndex
                    , timelineIndex = timelineIndex
                    , collapsableGroups = collapsableGroups
                }
            )
            (Json.Decode.field "testName" Json.Decode.string)
            (Json.Decode.field "stepIndex" Json.Decode.int)
            (Json.Decode.field "timelineIndex" Json.Decode.int)
            (Json.Decode.field "collapsableGroups" (Json.Decode.list collapsableGroupDecoder))
        )
        (Json.Decode.map2 Tuple.pair (boolOr True "showSteps") (boolOr True "showTimeline"))
        (Json.Decode.map2 Tuple.pair (boolOr False "showModel") (boolOr True "showChanges"))
        (Json.Decode.map2 Tuple.pair (boolOr True "showAllClients") (boolOr False "showEveryStep"))
        (Json.Decode.field "diffWithIndex" (Json.Decode.nullable Json.Decode.int))


collapsableGroupDecoder : Json.Decode.Decoder { name : String, isCollapsed : Bool }
collapsableGroupDecoder =
    Json.Decode.map2 (\name isCollapsed -> { name = name, isCollapsed = isCollapsed })
        (Json.Decode.field "name" Json.Decode.string)
        (Json.Decode.field "isCollapsed" Json.Decode.bool)


testToLocalStorage : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
testToLocalStorage testView2 =
    writeLocalStorage (testToSettings testView2)


testToSettings : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> LocalStorage
testToSettings testView2 =
    { testName = testView2.testName
    , stepIndex = testView2.stepIndex
    , timelineIndex = testView2.timelineIndex
    , collapsableGroups =
        List.map
            (\collapsableRange ->
                { name = collapsableRange.name
                , isCollapsed = SeqSet.member collapsableRange.startIndex testView2.collapsedGroups
                }
            )
            testView2.precomputed.collapsableGroupRanges
    , showSteps = testView2.showSteps
    , showTimeline = testView2.showTimeline
    , showModel = testView2.showModel
    , showChanges = testView2.showChanges
    , showAllClients = testView2.showAllClients
    , showEveryStep = testView2.showEveryStep
    , diffWithIndex = testView2.diffWithIndex
    }


writeLocalStorage : LocalStorage -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
writeLocalStorage data =
    Task.succeed ()
        |> Task.map
            (\() ->
                let
                    _ =
                        Lamdera.Debug.debugS currentTestLocalStorage { data = Json.Encode.encode 0 (encodeLocalStorage data) }
                in
                ()
            )
        |> Task.perform (\() -> NoOp)


{-| -}
stepTo :
    Bool
    -> Int
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    ->
        ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
stepTo fromArrowKey stepIndex currentTest =
    case Array.get stepIndex currentTest.steps of
        Just step ->
            let
                newTimeline : CurrentTimeline
                newTimeline =
                    eventTypeToTimelineType step.eventType

                timelineIndex =
                    if fromArrowKey && not currentTest.showEveryStep && (currentTest.showModel || not (isShowingAllClients currentTest)) then
                        -- Go through what everyone did, while you keep looking at the same client or model
                        currentTest.timelineIndex

                    else
                        arrayFindIndex newTimeline currentTest.precomputed.timelines |> Maybe.withDefault currentTest.timelineIndex

                currentTest2 =
                    { currentTest | stepIndex = stepIndex, timelineIndex = timelineIndex, moment = Nothing, playing = Nothing }
            in
            ( currentTest2
            , Cmd.batch
                [ testToLocalStorage currentTest2
                , scrollToStep currentTest2
                , updateUrl currentTest2
                , if fromArrowKey then
                    Task.andThen
                        (\container ->
                            let
                                stepIndex2 : Int
                                stepIndex2 =
                                    adjustColumnIndex
                                        (collapsedRanges currentTest2.collapsedGroups currentTest2.precomputed)
                                        stepIndex

                                x =
                                    toFloat stepIndex2 * timelineColumnWidth + container.element.x
                            in
                            if (x > container.viewport.width * 0.8) || (x < container.viewport.width * 0.2) then
                                Browser.Dom.setViewportOf
                                    timelineContainerId
                                    (toFloat stepIndex2 * timelineColumnWidth - container.viewport.width / 2)
                                    0

                            else
                                Task.succeed ()
                        )
                        (Browser.Dom.getElement timelineInnerContainerId)
                        |> Task.attempt (\_ -> NoOp)

                  else
                    Cmd.none
                ]
            )

        Nothing ->
            ( currentTest, Cmd.none )


{-| Wait a moment before changing the URL. Browsers don't allow it many times per second, which is what happens when you hold down an arrow key.
-}
updateUrl : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
updateUrl currentTest =
    Process.sleep 300 |> Task.perform (\() -> UpdateUrl currentTest.index currentTest.stepIndex)


{-| Make sure you can see the current step in the list.
-}
scrollToStep : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
scrollToStep currentTest =
    -- The list might not have this step in it until it's drawn again
    Process.sleep 0
        |> Task.andThen
            (\() ->
                Task.map3
                    (\step list viewport ->
                        { top = step.element.y - list.element.y + viewport.viewport.y
                        , height = step.element.height
                        , viewport = viewport.viewport
                        }
                    )
                    (Browser.Dom.getElement (stepRowId (selectedRow currentTest currentTest.stepIndex)))
                    (Browser.Dom.getElement stepListId)
                    (Browser.Dom.getViewportOf stepListId)
            )
        |> Task.andThen
            (\{ top, height, viewport } ->
                if top < viewport.y + 40 || top + height > viewport.y + viewport.height - 40 then
                    Browser.Dom.setViewportOf stepListId 0 (top - viewport.height / 3)

                else
                    Task.succeed ()
            )
        |> Task.attempt (\_ -> NoOp)


stepListId : String
stepListId =
    "e2e-steps"


stepRowId : Int -> String
stepRowId stepIndex =
    "e2e-step-" ++ String.fromInt stepIndex


toggleGroup :
    Int
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
toggleGroup startIndex test =
    updateTimelineViewData
        { test
            | collapsedGroups =
                if SeqSet.member startIndex test.collapsedGroups then
                    SeqSet.remove startIndex test.collapsedGroups

                else
                    SeqSet.insert startIndex test.collapsedGroups
        }


{-| Where to start looking at a test: at what went wrong, or else when the first screen shows up.
-}
firstInterestingStep : Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) -> Int
firstInterestingStep steps =
    let
        firstWhere : (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool) -> Maybe Int
        firstWhere predicate =
            Array.toIndexedList steps
                |> List.filter (\( _, step ) -> predicate step)
                |> List.head
                |> Maybe.map Tuple.first
    in
    case firstWhere (\step -> not (List.isEmpty step.testErrors)) of
        Just index ->
            index

        Nothing ->
            firstWhere (\step -> not (SeqDict.isEmpty step.frontends)) |> Maybe.withDefault 0


{-| What someone does with their pointer or keyboard in this step, and to what.
-}
type alias Gesture =
    { clientId : ClientId
    , target : Target
    , place : Place
    , kind : GestureKind
    }


type Place
    = Middle
    | FromCorner ( Float, Float )
    | -- A missing coordinate is the middle of the target
      OnScreen (Maybe Float) (Maybe Float)
    | WhereItWas


type GestureKind
    = Presses
    | HoldsDown
    | Moves
    | LetsGo
    | Types { fieldId : String, text : String }
    | -- The key, or the name of an event that has no other look
      ShowsKey String


gestureInStep : Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Maybe Gesture
gestureInStep step =
    case step.eventType of
        UserInputEvent { clientId, inputType } ->
            let
                on : HtmlId -> GestureKind -> Maybe Gesture
                on htmlId kind =
                    Just { clientId = clientId, target = Element (idText htmlId), place = Middle, kind = kind }

                at : HtmlId -> PointerEvent -> GestureKind -> Maybe Gesture
                at htmlId offset kind =
                    Just { clientId = clientId, target = Element (idText htmlId), place = FromCorner offset, kind = kind }

                idText : HtmlId -> String
                idText =
                    Effect.Browser.Dom.idToString
            in
            case inputType of
                UserClicksButton htmlId ->
                    on htmlId Presses

                UserInputsText htmlId text ->
                    on htmlId (Types { fieldId = idText htmlId, text = text })

                UserPressesKey htmlId key options ->
                    on htmlId (ShowsKey (Effect.Playback.keyName (List.map keyOptionName options) key))

                UserClicksLink href ->
                    Just { clientId = clientId, target = LinkTo href, place = Middle, kind = Presses }

                UserResizesWindow _ ->
                    Nothing

                UserPointerDownEvent htmlId offset ->
                    at htmlId offset HoldsDown

                UserPointerUpEvent htmlId offset ->
                    at htmlId offset LetsGo

                UserPointerEnterEvent htmlId offset ->
                    at htmlId offset Moves

                UserPointerLeaveEvent htmlId offset ->
                    at htmlId offset LetsGo

                UserPointerOutEvent htmlId offset ->
                    at htmlId offset LetsGo

                UserPointerMoveEvent htmlId offset ->
                    at htmlId offset Moves

                UserPointerOverEvent htmlId offset ->
                    at htmlId offset Moves

                UserPointerCancelEvent htmlId offset ->
                    at htmlId offset LetsGo

                UserTouchCancelEvent htmlId _ ->
                    on htmlId LetsGo

                UserTouchStartEvent htmlId _ ->
                    on htmlId HoldsDown

                UserTouchEndEvent htmlId _ ->
                    on htmlId LetsGo

                UserTouchMoveEvent htmlId _ ->
                    on htmlId Moves

                UserMouseEnterEvent htmlId offset ->
                    at htmlId offset Moves

                UserMouseLeaveEvent htmlId offset ->
                    at htmlId offset LetsGo

                UserMouseOutEvent htmlId offset ->
                    at htmlId offset LetsGo

                UserMouseMoveEvent htmlId offset ->
                    at htmlId offset Moves

                UserMouseOverEvent htmlId offset ->
                    at htmlId offset Moves

                UserMouseUpEvent htmlId offset ->
                    at htmlId offset LetsGo

                UserMouseDownEvent htmlId offset ->
                    at htmlId offset HoldsDown

                UserFocusEvent htmlId ->
                    on htmlId Presses

                UserBlurEvent _ ->
                    Nothing

                UserWheelEvent htmlId ->
                    on htmlId Moves

                UserCustomEvent htmlId "submit" _ ->
                    Just { clientId = clientId, target = SubmitButton (idText htmlId), place = Middle, kind = Presses }

                UserCustomEvent htmlId "click" _ ->
                    on htmlId Presses

                UserCustomEvent htmlId eventName value ->
                    let
                        dragging : GestureKind -> Maybe Gesture
                        dragging kind =
                            Just
                                { clientId = clientId
                                , target = Element (idText htmlId)
                                , place =
                                    case Json.Decode.decodeValue decodePlace value of
                                        Ok place ->
                                            place

                                        Err _ ->
                                            WhereItWas
                                , kind = kind
                                }
                    in
                    if List.member eventName [ "pointerdown", "mousedown", "touchstart" ] then
                        dragging HoldsDown

                    else if List.member eventName [ "pointermove", "mousemove", "touchmove" ] then
                        dragging Moves

                    else if List.member eventName [ "pointerup", "pointercancel", "mouseup", "touchend", "touchcancel" ] then
                        dragging LetsGo

                    else
                        on htmlId (ShowsKey eventName)

        _ ->
            Nothing


{-| Tests with their own pointer events only have the fields that the app looks at. Without a position the pointer stays where it was.
-}
decodePlace : Json.Decode.Decoder Place
decodePlace =
    let
        coordinate : String -> Json.Decode.Decoder Float
        coordinate axis =
            Json.Decode.oneOf
                [ Json.Decode.field ("client" ++ axis) Json.Decode.float
                , Json.Decode.field ("page" ++ axis) Json.Decode.float
                ]

        onScreen : Json.Decode.Decoder Place
        onScreen =
            Json.Decode.oneOf
                [ Json.Decode.map2 (\x y -> OnScreen (Just x) (Just y)) (coordinate "X") (coordinate "Y")
                , Json.Decode.map (\y -> OnScreen Nothing (Just y)) (coordinate "Y")
                , Json.Decode.map (\x -> OnScreen (Just x) Nothing) (coordinate "X")
                ]
    in
    Json.Decode.oneOf
        [ onScreen
        , Json.Decode.at [ "touches", "0" ] onScreen
        , Json.Decode.map2
            (\x y -> FromCorner ( x, y ))
            (Json.Decode.field "offsetX" Json.Decode.float)
            (Json.Decode.field "offsetY" Json.Decode.float)
        ]


keyOptionName : KeyOptions -> String
keyOptionName option =
    case option of
        Key_ShiftHeld ->
            "Shift"

        Key_CtrlHeld ->
            "Ctrl"

        Key_MetaHeld ->
            "Cmd"

        Key_AltHeld ->
            "Alt"


actingClient : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Maybe ClientId
actingClient currentTest =
    Array.get (visibleStepIndex currentTest) currentTest.steps
        |> Maybe.andThen gestureInStep
        |> Maybe.map .clientId


{-| Someone's screen says where the button is, so the pointer can go there. While playing, it gets pressed next.
-}
gotTarget : Int -> ClientId -> Maybe Rect -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) )
gotTarget windowWidth clientId maybeRect currentTest =
    let
        stepIndex : Int
        stepIndex =
            visibleStepIndex currentTest

        isLooking : Bool
        isLooking =
            isLookingForTarget currentTest
    in
    case ( maybeRect, Array.get stepIndex currentTest.steps |> Maybe.andThen gestureInStep ) of
        ( Just rect, Just gesture ) ->
            let
                previous : Maybe Pointer
                previous =
                    SeqDict.get clientId currentTest.pointers

                middle : ( Float, Float )
                middle =
                    ( rect.x + rect.width / 2, rect.y + rect.height / 2 )

                ( x, y ) =
                    case ( gesture.place, gesture.kind ) of
                        ( FromCorner ( offsetX, offsetY ), _ ) ->
                            ( rect.x + offsetX, rect.y + offsetY )

                        ( OnScreen screenX screenY, _ ) ->
                            ( Maybe.withDefault (Tuple.first middle) screenX, Maybe.withDefault (Tuple.second middle) screenY )

                        ( WhereItWas, _ ) ->
                            Maybe.map (\pointer -> ( pointer.x, pointer.y )) previous |> Maybe.withDefault middle

                        ( Middle, Types _ ) ->
                            -- Out of the way of the text
                            ( rect.x + rect.width * 0.75, rect.y + min 60 (rect.height * 0.6) )

                        ( Middle, _ ) ->
                            middle

                isHeldNow : Bool
                isHeldNow =
                    Maybe.map .isHeld previous |> Maybe.withDefault False

                ( wasHeld, isHeld ) =
                    case gesture.kind of
                        HoldsDown ->
                            ( False, True )

                        Moves ->
                            ( isHeldNow, isHeldNow )

                        LetsGo ->
                            ( isHeldNow, False )

                        _ ->
                            ( False, False )

                glideTime : Float
                glideTime =
                    case previous of
                        Just from ->
                            -- The screens are usually drawn smaller than they are
                            Effect.Playback.glideTime (sqrt ((x - from.x) ^ 2 + (y - from.y) ^ 2) * min 1 (toFloat windowWidth / 2400))
                                |> min
                                    (if currentTest.playing == Nothing then
                                        260

                                     else
                                        1000
                                    )
                                |> (\milliseconds -> milliseconds / currentTest.speed)

                        Nothing ->
                            180 / currentTest.speed

                currentTest2 : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                currentTest2 =
                    { currentTest
                        | pointers =
                            SeqDict.insert
                                clientId
                                { stepIndex = stepIndex, x = x, y = y, target = rect, glideTime = glideTime, wasHeld = wasHeld, isHeld = isHeld }
                                currentTest.pointers
                        , noteSeen =
                            Maybe.map
                                (\note ->
                                    let
                                        seen : NoteSeen
                                        seen =
                                            noteSeenNow note currentTest
                                                |> Maybe.withDefault { startIndex = note.startIndex, first = Nothing, latest = Nothing, avoid = [] }
                                    in
                                    if List.member ( clientId, rect ) seen.avoid then
                                        seen

                                    else
                                        { seen | avoid = ( clientId, rect ) :: seen.avoid }
                                )
                                (currentNote currentTest)
                    }
            in
            if isLooking then
                playAfter
                    (glideTime
                        * currentTest.speed
                        + (if wasHeld then
                            0

                           else
                            140
                          )
                    )
                    { phase = MovingPointer, shown = Nothing }
                    currentTest2

            else
                ( currentTest2, Cmd.none )

        _ ->
            if isLooking then
                -- It isn't on the screen, so there's nowhere to point
                playAfter 300 { phase = Pressing, shown = Nothing } { currentTest | pointers = SeqDict.remove clientId currentTest.pointers }

            else
                ( { currentTest | pointers = SeqDict.remove clientId currentTest.pointers }, Cmd.none )


pressPlay : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) )
pressPlay currentTest =
    let
        stepIndex : Int
        stepIndex =
            visibleStepIndex currentTest
    in
    if currentTest.playing /= Nothing then
        let
            isPastPress : Bool
            isPastPress =
                case Maybe.map .phase currentTest.playing of
                    Just LookingForTarget ->
                        False

                    Just MovingPointer ->
                        False

                    _ ->
                        True
        in
        ( { currentTest
            | playing = Nothing
            , moment =
                if isPastPress then
                    Just After

                else
                    currentTest.moment
          }
        , Cmd.none
        )

    else if isBeforeStep currentTest then
        playStep stepIndex currentTest

    else
        case nextStep 1 currentTest of
            Just next ->
                playStep next currentTest

            Nothing ->
                playStep
                    (firstInterestingStep (Array.map (\step -> { step | testErrors = [] }) currentTest.steps))
                    { currentTest | pointers = SeqDict.empty }


{-| Go to a step and play it: the pointer goes to what it's about, presses it, and then we see what that did.
-}
playStep : Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) )
playStep stepIndex currentTest =
    let
        opened : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        opened =
            if SeqSet.member stepIndex currentTest.collapsedGroups then
                -- Otherwise we'd skip everything that's in it
                toggleGroup stepIndex currentTest

            else
                currentTest

        ( currentTest2, cmd ) =
            stepTo True stepIndex opened

        ( currentTest3, cmd2 ) =
            case Array.get stepIndex currentTest2.steps of
                Just step ->
                    if not (List.isEmpty step.testErrors) && stepIndex /= currentTest.stepIndex then
                        -- This is where the test failed, which is what you came for
                        ( currentTest2, Cmd.none )

                    else if gestureInStep step == Nothing then
                        showEffect currentTest2

                    else
                        ( { currentTest2 | playing = Just { phase = LookingForTarget, shown = Nothing } }, Cmd.none )

                Nothing ->
                    ( currentTest2, Cmd.none )
    in
    ( currentTest3, Cmd.batch [ cmd, cmd2 ] )


playAfter : Float -> Playing -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) )
playAfter milliseconds playing currentTest =
    playAfterTask (Process.sleep (milliseconds / currentTest.speed)) playing currentTest


playAfterTask : Task.Task Never () -> Playing -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) )
playAfterTask task playing currentTest =
    let
        turn : Int
        turn =
            currentTest.playbackTurn + 1
    in
    ( { currentTest | playing = Just playing, playbackTurn = turn }
    , Effect.ViewerFrame.drawn
        |> Task.andThen (\() -> task)
        |> Task.perform (\() -> PlaybackContinues turn)
    )


continuePlaying : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) )
continuePlaying currentTest =
    let
        stepIndex : Int
        stepIndex =
            visibleStepIndex currentTest

        gesture : Maybe Gesture
        gesture =
            Array.get stepIndex currentTest.steps |> Maybe.andThen gestureInStep
    in
    case currentTest.playing of
        Nothing ->
            ( currentTest, Cmd.none )

        Just playing ->
            case playing.phase of
                LookingForTarget ->
                    ( currentTest, Cmd.none )

                MovingPointer ->
                    case Maybe.map (\{ clientId, kind } -> ( clientId, kind )) gesture of
                        Just ( clientId, Types { fieldId, text } ) ->
                            playAfterTask
                                (Effect.ViewerFrame.typeText
                                    { iframeId = frameId clientId, stepIndex = stepIndex }
                                    { fieldId = fieldId
                                    , text = text
                                    , milliseconds = clamp 150 1100 (toFloat (String.length text) * 55) / currentTest.speed
                                    }
                                    |> Task.andThen (\() -> Process.sleep (200 / currentTest.speed))
                                )
                                { phase = Typing, shown = Nothing }
                                currentTest

                        Just ( _, Moves ) ->
                            showEffect currentTest

                        Just ( _, LetsGo ) ->
                            showEffect currentTest

                        _ ->
                            playAfter 130 { phase = Pressing, shown = Nothing } currentTest

                Pressing ->
                    showEffect currentTest

                Typing ->
                    showEffect currentTest

                Flowing (next :: rest) ->
                    playAfter Effect.Playback.frameTime { phase = Flowing rest, shown = Just next } currentTest

                Flowing [] ->
                    playAfter (restTime stepIndex currentTest) { playing | phase = Resting } currentTest

                Resting ->
                    case nextStep 1 currentTest of
                        Just next ->
                            playStep next currentTest

                        Nothing ->
                            ( { currentTest | playing = Nothing, moment = Just After }, Cmd.none )


{-| Show what a step did, and then what happened by itself until the next one.
-}
showEffect : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel, Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) )
showEffect currentTest =
    let
        stepIndex : Int
        stepIndex =
            visibleStepIndex currentTest

        startedAt : Int
        startedAt =
            millisAt stepIndex

        millisAt : Int -> Int
        millisAt index =
            Array.get index currentTest.steps |> Maybe.map (\step -> Time.posixToMillis step.time) |> Maybe.withDefault 0
    in
    case
        List.filter (\range -> range.startIndex == stepIndex) currentTest.precomputed.foldedRanges
            |> List.concatMap (\range -> List.range (stepIndex + 1) range.endIndex)
            |> List.map (\index -> ( index, millisAt index ))
            |> Effect.Playback.frames startedAt
    of
        [] ->
            playAfter (restTime stepIndex currentTest) { phase = Resting, shown = Just stepIndex } currentTest

        first :: rest ->
            playAfter
                (if millisAt first - startedAt <= 1000 && not (List.isEmpty rest) then
                    -- See what the click did before time starts flying
                    300

                 else
                    Effect.Playback.frameTime
                )
                { phase = Flowing rest, shown = Just first }
                currentTest


{-| How long to look at a step before we go on.
-}
restTime : Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Float
restTime stepIndex currentTest =
    case Array.get stepIndex currentTest.steps |> Maybe.map .eventType of
        Just (UserInputEvent _) ->
            if Array.get stepIndex currentTest.steps |> Maybe.andThen gestureInStep |> Maybe.map (\{ kind } -> kind == Moves || kind == HoldsDown) |> Maybe.withDefault False then
                -- Don't let a drag fall apart into steps
                80

            else
                600

        Just (FrontendInitEvent _) ->
            900

        Just (CheckStateEvent _) ->
            550

        Just (CollapsableGroupStart _ (Just explanation)) ->
            Effect.Note.readingTime explanation

        Just (CollapsableGroupStart _ Nothing) ->
            350

        _ ->
            if currentTest.showEveryStep then
                200

            else
                500


{-| An outline around what's about to be pressed.
-}
targetView : Float -> Bool -> ClientId -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html msg
targetView scale isActing clientId testView_ =
    case SeqDict.get clientId testView_.pointers of
        Just { stepIndex, target, wasHeld } ->
            if isActing && not wasHeld && stepIndex == visibleStepIndex testView_ && isBeforeStep testView_ then
                Html.span
                    [ class "e2e-target"
                    , Html.Attributes.style "left" (String.fromFloat (target.x * scale - 3) ++ "px")
                    , Html.Attributes.style "top" (String.fromFloat (target.y * scale - 3) ++ "px")
                    , Html.Attributes.style "width" (String.fromFloat (target.width * scale + 6) ++ "px")
                    , Html.Attributes.style "height" (String.fromFloat (target.height * scale + 6) ++ "px")
                    ]
                    []

            else
                Html.text ""

        Nothing ->
            Html.text ""


pointerView : Float -> Bool -> ClientId -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html msg
pointerView scale isActing clientId testView_ =
    case SeqDict.get clientId testView_.pointers of
        Just pointer ->
            let
                currentIndex : Int
                currentIndex =
                    visibleStepIndex testView_

                gesture : Maybe GestureKind
                gesture =
                    if pointer.stepIndex == currentIndex then
                        Array.get currentIndex testView_.steps |> Maybe.andThen gestureInStep |> Maybe.map .kind

                    else
                        Nothing

                phase : Maybe Phase
                phase =
                    Maybe.map .phase testView_.playing

                isDone : Bool
                isDone =
                    not (isBeforeStep testView_) || phase == Just Typing

                hasRipple : Bool
                hasRipple =
                    isDone
                        && (case gesture of
                                Just Presses ->
                                    True

                                Just HoldsDown ->
                                    True

                                Just (Types _) ->
                                    True

                                _ ->
                                    False
                           )
            in
            Html.span
                [ Html.Attributes.classList
                    [ ( "e2e-pointer", True )
                    , ( "e2e-is-idle", not isActing || pointer.stepIndex > currentIndex )
                    , ( "e2e-is-down"
                      , (phase == Just Pressing)
                            || (if isDone || pointer.stepIndex /= currentIndex then
                                    pointer.isHeld

                                else
                                    pointer.wasHeld
                               )
                      )
                    ]
                , Html.Attributes.style
                    "transform"
                    ("translate(" ++ String.fromFloat (pointer.x * scale) ++ "px, " ++ String.fromFloat (pointer.y * scale) ++ "px)")
                , Html.Attributes.style "transition-duration" (String.fromInt (round pointer.glideTime) ++ "ms, 200ms")
                , Html.Attributes.attribute "aria-hidden" "true"
                ]
                [ if hasRipple then
                    Html.span [ class "e2e-ripple" ] []

                  else
                    Html.text ""
                , Svg.svg
                    [ Svg.Attributes.width "26", Svg.Attributes.height "26", Svg.Attributes.viewBox "0 0 26 26" ]
                    [ Svg.path
                        [ Svg.Attributes.d "M3 3 21.5 9.8 13.4 13.4 9.8 21.5Z"
                        , Svg.Attributes.style "fill: var(--e2e-hand); stroke: #fff; stroke-width: 2; stroke-linejoin: round"
                        ]
                        []
                    ]
                , case gesture of
                    Just (ShowsKey name) ->
                        Html.span [ class "e2e-key" ] [ Html.text name ]

                    _ ->
                        Html.text ""
                ]

        Nothing ->
            Html.text ""


{-| -}
checkCachedElmValue :
    ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    )
    ->
        ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
checkCachedElmValue ( Model model, cmdA ) =
    let
        ( model2, cmdB ) =
            updateCurrentTest
                (\currentTest ->
                    ( case ( currentTest.showModel, model.tests ) of
                        ( True, Just (Ok tests) ) ->
                            case getAt currentTest.index (flattenEndToEndTestGroup tests) of
                                Just test ->
                                    let
                                        state : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                                        state =
                                            getState test

                                        steps2 : Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
                                        steps2 =
                                            case
                                                currentStepIndex
                                                    currentTest.timelineIndex
                                                    (shownStepIndex currentTest)
                                                    currentTest.collapsedGroups
                                                    currentTest.steps
                                                    currentTest.precomputed
                                            of
                                                Just currentIndex ->
                                                    updateAt
                                                        currentIndex
                                                        (\event ->
                                                            case event.cachedElmValue of
                                                                Just _ ->
                                                                    event

                                                                Nothing ->
                                                                    checkCachedElmValueHelper event state
                                                        )
                                                        currentTest.steps

                                                Nothing ->
                                                    currentTest.steps
                                    in
                                    { currentTest
                                        | steps =
                                            case compareWith currentTest of
                                                Just previousIndex ->
                                                    updateAt
                                                        previousIndex
                                                        (\event ->
                                                            case event.cachedElmValue of
                                                                Just _ ->
                                                                    event

                                                                Nothing ->
                                                                    checkCachedElmValueHelper event state
                                                        )
                                                        steps2

                                                Nothing ->
                                                    steps2
                                    }

                                Nothing ->
                                    currentTest

                        _ ->
                            currentTest
                    , Cmd.none
                    )
                )
                (Model model)
    in
    ( model2, Cmd.batch [ cmdA, cmdB ] )


{-| -}
eventTypeToTimelineType : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> CurrentTimeline
eventTypeToTimelineType eventType =
    case eventType of
        UpdateFromFrontendEvent _ ->
            BackendTimeline

        UpdateFromBackendEvent { clientId } ->
            FrontendTimeline clientId

        BackendUpdateEvent _ _ ->
            BackendTimeline

        FrontendUpdateEvent clientId _ _ ->
            FrontendTimeline clientId

        TestEvent maybeClientId _ ->
            case maybeClientId of
                Just clientId ->
                    FrontendTimeline clientId

                Nothing ->
                    BackendTimeline

        BackendInitEvent _ ->
            BackendTimeline

        FrontendInitEvent { clientId } ->
            FrontendTimeline clientId

        CheckStateEvent { checkType } ->
            case checkType of
                CheckFrontendView clientId _ ->
                    FrontendTimeline clientId

                CheckFrontendState clientId ->
                    FrontendTimeline clientId

                CheckState ->
                    BackendTimeline

                CheckBackend ->
                    BackendTimeline

        UserInputEvent data ->
            FrontendTimeline data.clientId

        SnapshotEvent data ->
            FrontendTimeline data.clientId

        ManuallySendToBackend data ->
            FrontendTimeline data.clientId

        ManuallySendPortEvent data ->
            FrontendTimeline data.clientId

        ManuallySendPortBytesEvent data ->
            FrontendTimeline data.clientId

        EffectFailedEvent maybeClientId _ ->
            case maybeClientId of
                Just clientId ->
                    FrontendTimeline clientId

                Nothing ->
                    BackendTimeline

        NavigateBack clientId ->
            FrontendTimeline clientId

        NavigateForward clientId ->
            FrontendTimeline clientId

        SetLatency clientId _ ->
            FrontendTimeline clientId

        CollapsableGroupStart _ _ ->
            BackendTimeline

        CollapsableGroupEnd _ ->
            BackendTimeline

        WebsocketSendStringEvent maybeClientId _ _ ->
            case maybeClientId of
                Just clientId ->
                    FrontendTimeline clientId

                Nothing ->
                    BackendTimeline

        WebsocketCloseEvent maybeClientId _ _ _ ->
            case maybeClientId of
                Just clientId ->
                    FrontendTimeline clientId

                Nothing ->
                    BackendTimeline


{-| -}
isSkippable : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
isSkippable eventType =
    case eventType of
        TestEvent _ _ ->
            True

        UserInputEvent _ ->
            True

        CheckStateEvent _ ->
            True

        UpdateFromFrontendEvent _ ->
            False

        UpdateFromBackendEvent _ ->
            False

        BackendUpdateEvent _ _ ->
            False

        FrontendUpdateEvent _ _ _ ->
            False

        BackendInitEvent _ ->
            False

        FrontendInitEvent _ ->
            False

        SnapshotEvent _ ->
            True

        ManuallySendToBackend _ ->
            True

        ManuallySendPortEvent _ ->
            True

        ManuallySendPortBytesEvent _ ->
            True

        EffectFailedEvent _ _ ->
            True

        NavigateBack _ ->
            True

        NavigateForward _ ->
            True

        SetLatency _ _ ->
            True

        CollapsableGroupStart _ _ ->
            True

        CollapsableGroupEnd _ ->
            True

        WebsocketSendStringEvent _ _ _ ->
            True

        WebsocketCloseEvent _ _ _ _ ->
            True


{-| -}
nextTimelineStep :
    Bool
    -> Int
    -> CurrentTimeline
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Maybe ( Int, Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
nextTimelineStep skipTestEvents stepIndex timeline test =
    if stepIndex >= Array.length test.steps then
        Nothing

    else
        let
            collapsedRanges2 : List CollapsableRange
            collapsedRanges2 =
                collapsedRanges test.collapsedGroups test.precomputed
        in
        Array.slice (stepIndex + 1) (Array.length test.steps) test.steps
            |> Array.foldl
                (\step state ->
                    case state of
                        Done _ ->
                            state

                        Continue index ->
                            if (skipTestEvents && isSkippable step.eventType) || isEventHidden collapsedRanges2 index then
                                Continue (index + 1)

                            else if eventTypeToTimelineType step.eventType == timeline then
                                Done ( index, step )

                            else
                                Continue (index + 1)
                )
                (Continue (stepIndex + 1))
            |> (\a ->
                    case a of
                        Continue _ ->
                            Nothing

                        Done b ->
                            Just b
               )


{-| -}
previousTimelineStep :
    Bool
    -> Bool
    -> Int
    -> CurrentTimeline
    -> Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> SeqSet Int
    -> TestViewPrecomputed
    -> Maybe ( Int, Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
previousTimelineStep skipCollapsedEvents skipTestEvents stepIndex timeline steps collapsedGroups precomputed =
    if stepIndex <= 0 then
        Nothing

    else
        let
            collapsedRanges2 : List CollapsableRange
            collapsedRanges2 =
                collapsedRanges collapsedGroups precomputed
        in
        Array.slice 0 stepIndex steps
            |> Array.foldr
                (\step state ->
                    case state of
                        Done _ ->
                            state

                        Continue index ->
                            if
                                (skipTestEvents && isSkippable step.eventType)
                                    || (skipCollapsedEvents && isEventHidden collapsedRanges2 index)
                            then
                                Continue (index - 1)

                            else if eventTypeToTimelineType step.eventType == timeline then
                                Done ( index, step )

                            else
                                Continue (index - 1)
                )
                (Continue (stepIndex - 1))
            |> (\a ->
                    case a of
                        Continue _ ->
                            Nothing

                        Done b ->
                            Just b
               )


{-| Find the latest valid frontend timeline event for diffing
-}
previousFrontendTimelineStep :
    Int
    -> Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> Maybe Int
previousFrontendTimelineStep stepIndex steps =
    if stepIndex <= 0 then
        Nothing

    else
        Array.slice 0 stepIndex steps
            |> Array.foldr
                (\step state ->
                    case state of
                        Done _ ->
                            state

                        Continue index ->
                            if isSkippable step.eventType then
                                Continue (index - 1)

                            else
                                case eventTypeToTimelineType step.eventType of
                                    FrontendTimeline _ ->
                                        Done index

                                    BackendTimeline ->
                                        Continue (index - 1)
                )
                (Continue (stepIndex - 1))
            |> (\a ->
                    case a of
                        Continue _ ->
                            Nothing

                        Done b ->
                            Just b
               )


{-| -}
type Fold c d
    = Continue c
    | Done d


{-| -}
currentTimeline : Int -> Array CurrentTimeline -> CurrentTimeline
currentTimeline timelineIndex timelines =
    Array.get timelineIndex timelines |> Maybe.withDefault BackendTimeline


{-| -}
checkCachedElmValueHelper :
    Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
checkCachedElmValueHelper event state =
    { event
        | cachedElmValue =
            case event.eventType of
                BackendUpdateEvent msg cmd3 ->
                    { diff =
                        DebugParser.valueToElmValue
                            { newSubscriptions = state.backendApp.subscriptions event.backend
                            , newModel = event.backend
                            }
                    , noDiff =
                        DebugParser.valueToElmValue
                            { backendMsg = msg
                            , cmds = cmd3
                            }
                    }
                        |> Just

                UpdateFromFrontendEvent { toBackend, cmds } ->
                    { diff =
                        DebugParser.valueToElmValue
                            { newSubscriptions = state.backendApp.subscriptions event.backend
                            , newModel = event.backend
                            }
                    , noDiff =
                        DebugParser.valueToElmValue
                            { toBackend = toBackend
                            , cmds = cmds
                            }
                    }
                        |> Just

                UpdateFromBackendEvent { clientId, toFrontend, cmds } ->
                    case SeqDict.get clientId event.frontends of
                        Just frontend ->
                            { diff =
                                DebugParser.valueToElmValue
                                    { newSubscriptions = state.frontendApp.subscriptions frontend.model
                                    , newModel = frontend.model
                                    }
                            , noDiff =
                                DebugParser.valueToElmValue
                                    { toFrontend = toFrontend
                                    , cmds = cmds
                                    }
                            }
                                |> Just

                        Nothing ->
                            Nothing

                FrontendUpdateEvent clientId frontendMsg cmd3 ->
                    case SeqDict.get clientId event.frontends of
                        Just frontend ->
                            { diff =
                                DebugParser.valueToElmValue
                                    { newSubscriptions = state.frontendApp.subscriptions frontend.model
                                    , newModel = frontend.model
                                    }
                            , noDiff =
                                DebugParser.valueToElmValue
                                    { frontendMsg = frontendMsg
                                    , cmds = cmd3
                                    }
                            }
                                |> Just

                        Nothing ->
                            Nothing

                BackendInitEvent cmd3 ->
                    { diff =
                        DebugParser.valueToElmValue
                            { newSubscriptions = state.backendApp.subscriptions event.backend
                            , newModel = event.backend
                            }
                    , noDiff = DebugParser.valueToElmValue { cmds = cmd3 }
                    }
                        |> Just

                FrontendInitEvent data ->
                    case SeqDict.get data.clientId event.frontends of
                        Just frontend ->
                            { diff =
                                DebugParser.valueToElmValue
                                    { newSubscriptions = state.frontendApp.subscriptions frontend.model
                                    , newModel = frontend.model
                                    }
                            , noDiff = DebugParser.valueToElmValue { cmds = data.cmds }
                            }
                                |> Just

                        Nothing ->
                            Nothing

                TestEvent _ _ ->
                    Nothing

                CheckStateEvent _ ->
                    Nothing

                UserInputEvent _ ->
                    Nothing

                SnapshotEvent _ ->
                    Nothing

                ManuallySendToBackend _ ->
                    Nothing

                ManuallySendPortEvent _ ->
                    Nothing

                ManuallySendPortBytesEvent _ ->
                    Nothing

                EffectFailedEvent _ _ ->
                    Nothing

                NavigateBack _ ->
                    Nothing

                NavigateForward _ ->
                    Nothing

                SetLatency _ _ ->
                    Nothing

                CollapsableGroupStart _ _ ->
                    Nothing

                CollapsableGroupEnd _ ->
                    Nothing

                WebsocketSendStringEvent _ _ _ ->
                    Nothing

                WebsocketCloseEvent _ _ _ _ ->
                    Nothing
    }


{-| -}
updateAt : Int -> (b -> b) -> Array b -> Array b
updateAt index mapFunc array =
    case Array.get index array of
        Just item ->
            Array.set index (mapFunc item) array

        Nothing ->
            array


{-| -}
updateCurrentTest :
    (TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
     ->
        ( TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
    )
    -> Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    ->
        ( Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
        , Cmd (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        )
updateCurrentTest func (Model model) =
    case model.currentTest of
        Just currentTest ->
            let
                ( currentTest2, cmd ) =
                    func currentTest
            in
            ( Model { model | currentTest = Just currentTest2 }, cmd )

        Nothing ->
            ( Model model, Cmd.none )


{-| -}
view :
    Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Browser.Document (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
view (Model model) =
    case ( model.tests, model.currentTest ) of
        ( Just (Ok tests), Just testView_ ) ->
            case List.filter (\test -> test.index == testView_.index) (testsWithGroups tests) of
                { groups, instructions } :: _ ->
                    { title =
                        if model.onlyClient == Nothing then
                            testView_.testName

                        else
                            -- This is how the viewer around it knows which step is on the screen
                            testView_.testName ++ " #" ++ String.fromInt testView_.stepIndex
                    , body =
                        case model.onlyClient of
                            Just { clientId } ->
                                onlyClientView clientId instructions testView_

                            Nothing ->
                                testView model.windowSize groups testView_
                    }

                [] ->
                    messageView "This test isn't there anymore."

        ( Just (Ok tests), Nothing ) ->
            { title = "End-to-end tests", body = overview model.search (testsWithGroups tests) model.testResults }

        ( Just (Err error), _ ) ->
            messageView (fileLoadErrorToString error)

        ( Nothing, _ ) ->
            messageView "Loading the files your tests use…"


messageView : String -> Browser.Document (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
messageView message =
    { title = "End-to-end tests"
    , body =
        viewerContainer
            [ Html.header [ class "e2e-bar" ] [ Html.div [ class "e2e-path" ] [ Html.h1 [] [ Html.text "End-to-end tests" ] ] ]
            , Html.div [ class "e2e-empty" ] [ Html.p [] [ Html.text message ] ]
            ]
    }


class : String -> Html.Attribute msg
class =
    Html.Attributes.class


viewerContainer : List (Html msg) -> List (Html msg)
viewerContainer body =
    [ Effect.ViewerStyle.view
    , Html.div [ class "e2e-viewer" ] body
    ]


toolButton : { icon : Icon, label : String, title : String, isPressed : Bool, class : String, onPress : msg } -> Html msg
toolButton config =
    Html.button
        [ class ("e2e-button " ++ config.class)
        , Html.Attributes.attribute "aria-pressed" (boolToString config.isPressed)
        , Html.Attributes.title config.title
        , Html.Events.onClick config.onPress
        ]
        [ Icon.view 16 config.icon, Html.span [] [ Html.text config.label ] ]


choice : String -> List { label : String, title : String, isPressed : Bool, onPress : msg } -> Html msg
choice name options =
    Html.div
        [ class "e2e-choice", Html.Attributes.attribute "role" "group", Html.Attributes.attribute "aria-label" name ]
        (List.map
            (\option ->
                Html.button
                    [ class "e2e-button"
                    , Html.Attributes.attribute "aria-pressed" (boolToString option.isPressed)
                    , Html.Attributes.title option.title
                    , Html.Events.onClick option.onPress
                    ]
                    [ Html.text option.label ]
            )
            options
        )


boolToString : Bool -> String
boolToString bool =
    if bool then
        "true"

    else
        "false"


{-| -}
fileLoadErrorToString : FileLoadError -> String
fileLoadErrorToString error =
    "Failed to load \""
        ++ error.name
        ++ "\" "
        ++ (case error.error of
                HttpError Http.NetworkError ->
                    "due to a network error"

                HttpError (Http.BadUrl _) ->
                    "because the path is invalid"

                HttpError Http.Timeout ->
                    "due to a network timeout"

                HttpError (Http.BadStatus code) ->
                    "and instead got a " ++ String.fromInt code ++ " error"

                HttpError (Http.BadBody _) ->
                    "due to a bad response body"

                TextureError WebGLFix.Texture.LoadError ->
                    "due to the file not being found or a network error"

                TextureError (WebGLFix.Texture.SizeError w h) ->
                    "due to the texture being an invalid size (width: " ++ String.fromInt w ++ ", height: " ++ String.fromInt h ++ ")"
           )


{-| -}
getAt : Int -> List a -> Maybe a
getAt index list =
    List.drop index list |> List.head


type alias ListedTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel =
    { index : Int
    , groups : List String
    , instructions : EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    }


{-| In the same order as flattenEndToEndTestGroup
-}
testsWithGroups :
    List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> List (ListedTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
testsWithGroups tests =
    let
        helper :
            List String
            -> List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
            -> List ( List String, EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
        helper groups list =
            List.concatMap
                (\testOrGroup ->
                    case testOrGroup of
                        EndToEndTest test ->
                            [ ( groups, test ) ]

                        EndToEndTestGroup name tests2 ->
                            helper (groups ++ [ name ]) tests2
                )
                list
    in
    helper [] tests
        |> List.indexedMap (\index ( groups, test ) -> { index = index, groups = groups, instructions = test })


overview :
    String
    -> List (ListedTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> List (Result TestError ())
    -> List (Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
overview search tests testResults =
    let
        rows : List { index : Int, groups : List String, name : String, result : Maybe (Result TestError ()) }
        rows =
            List.map2
                (\test result -> { index = test.index, groups = test.groups, name = getTestName test.instructions, result = result })
                tests
                (List.map Just testResults ++ List.repeat (List.length tests - List.length testResults) Nothing)

        matching : List { index : Int, groups : List String, name : String, result : Maybe (Result TestError ()) }
        matching =
            List.filter (\row -> Effect.StepText.matches search (String.join " " (row.groups ++ [ row.name ]))) rows

        failed : List { index : Int, groups : List String, name : String, result : Maybe (Result TestError ()) }
        failed =
            List.filter (\row -> hasFailed row.result) matching

        failedCount : Int
        failedCount =
            List.length (List.filter (\row -> hasFailed row.result) rows)

        finished : Int
        finished =
            List.length testResults

        total : Int
        total =
            List.length tests

        summary : String
        summary =
            if finished < total then
                String.fromInt finished ++ " of " ++ String.fromInt total ++ " finished"

            else if failedCount == 0 then
                String.fromInt total ++ " passed"

            else
                String.fromInt (total - failedCount) ++ " passed"
    in
    viewerContainer
        [ Html.header
            [ class "e2e-bar" ]
            [ Html.div
                [ class "e2e-path" ]
                [ Html.h1 [] [ Html.text "End-to-end tests" ]
                , Html.span
                    [ class "e2e-summary", Html.Attributes.attribute "role" "status" ]
                    [ Html.text summary
                    , if failedCount == 0 then
                        Html.text ""

                      else
                        Html.span [ class "e2e-failed" ] [ Html.text (", " ++ String.fromInt failedCount ++ " failed") ]
                    ]
                ]
            , Html.label
                [ class "e2e-search" ]
                [ Icon.view 16 Icon.Search
                , Html.input
                    [ Html.Attributes.type_ "search"
                    , Html.Attributes.placeholder "Find a test"
                    , Html.Attributes.attribute "aria-label" "Find a test"
                    , Html.Attributes.value search
                    , Html.Events.onInput TypedSearch
                    ]
                    []
                ]
            ]
        , Html.main_
            [ class "e2e-tests" ]
            [ Html.div
                [ class "e2e-tests-inner" ]
                (if List.isEmpty tests then
                    [ Html.div
                        [ class "e2e-empty" ]
                        [ Html.p [] [ Html.text "There aren't any tests yet. Write one with Effect.Test.start and pass it to the viewer." ] ]
                    ]

                 else if List.isEmpty matching then
                    [ Html.div
                        [ class "e2e-empty" ]
                        [ Html.p [] [ Html.text ("No test has \"" ++ search ++ "\" in its name.") ]
                        , Html.button
                            [ class "e2e-button", Html.Attributes.attribute "aria-pressed" "true", Html.Events.onClick (TypedSearch "") ]
                            [ Html.text "Show every test" ]
                        ]
                    ]

                 else
                    (if List.isEmpty failed then
                        []

                     else
                        [ testSection True "Failed" failed ]
                    )
                        ++ List.map
                            (\( groups, inGroup ) ->
                                testSection
                                    False
                                    (if List.isEmpty groups then
                                        if List.isEmpty failed && List.all (\row -> List.isEmpty row.groups) matching then
                                            ""

                                        else
                                            "Tests"

                                     else
                                        String.join " / " groups
                                    )
                                    inGroup
                            )
                            (neighboursBy .groups matching)
                )
            ]
        ]


hasFailed : Maybe (Result TestError ()) -> Bool
hasFailed result =
    case result of
        Just (Err _) ->
            True

        _ ->
            False


neighboursBy : (a -> b) -> List a -> List ( b, List a )
neighboursBy toKey list =
    List.foldr
        (\item groups ->
            case groups of
                ( key, items ) :: rest ->
                    if key == toKey item then
                        ( key, item :: items ) :: rest

                    else
                        ( toKey item, [ item ] ) :: groups

                [] ->
                    [ ( toKey item, [ item ] ) ]
        )
        []
        list


testSection :
    Bool
    -> String
    -> List { index : Int, groups : List String, name : String, result : Maybe (Result TestError ()) }
    -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
testSection showErrors name rows =
    Html.section
        [ class "e2e-section" ]
        [ if name == "" then
            Html.text ""

          else
            Html.h2
                [ class "e2e-section-title" ]
                [ Html.text name
                , Html.span
                    []
                    [ Html.text
                        (case List.length rows of
                            1 ->
                                "1 test"

                            count ->
                                String.fromInt count ++ " tests"
                        )
                    ]
                ]
        , Html.ul [] (List.map (\row -> Html.li [] [ testResultRow showErrors row.index row.name row.result ]) rows)
        ]


testResultRow : Bool -> Int -> String -> Maybe (Result TestError ()) -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
testResultRow showErrors index name testResult =
    Html.button
        [ class "e2e-test", Html.Events.onClick (PressedViewTest index) ]
        (case testResult of
            Just (Ok ()) ->
                [ testStatus "e2e-passed" "Passed" Icon.Check, Html.span [] [ Html.text name ] ]

            Just (Err error) ->
                [ testStatus "e2e-failed" "Failed" Icon.Cross
                , Html.span [] [ Html.text name ]
                , if showErrors then
                    Html.pre [] [ Html.text (testErrorToString error) ]

                  else
                    Html.text ""
                ]

            Nothing ->
                [ testStatus "" "Not finished" Icon.Dot, Html.span [] [ Html.text name ] ]
        )


testStatus : String -> String -> Icon -> Html msg
testStatus extraClass label icon =
    Html.span
        [ class ("e2e-test-status " ++ extraClass)
        , Html.Attributes.attribute "role" "img"
        , Html.Attributes.attribute "aria-label" label
        ]
        [ Icon.view 16 icon ]


{-| -}
getState :
    EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
getState instructions =
    case instructions of
        NextStep _ instructions_ ->
            getState instructions_

        AndThen _ instructions_ ->
            getState instructions_

        Start state ->
            state


{-| -}
getTestName : EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> String
getTestName instructions =
    case instructions of
        NextStep _ instructions_ ->
            getTestName instructions_

        AndThen _ instructions_ ->
            getTestName instructions_

        Start state ->
            state.testName


{-| -}
modelView :
    SeqDict (List PathNode) CollapsedField
    -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
modelView collapsedFields event =
    case event.cachedElmValue of
        Just elmValue ->
            Html.div
                []
                [ Effect.TreeView.treeView treeViewConfig 0 [] collapsedFields elmValue.diff
                , Effect.TreeView.treeView treeViewConfig 0 [] collapsedFields elmValue.noDiff
                ]

        Nothing ->
            Html.text "Failed to show model"


{-| -}
treeViewConfig : Effect.TreeView.MsgConfig (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
treeViewConfig =
    { pressedExpandField = PressedExpandField
    , pressedCollapseField = PressedCollapseField
    }


{-| -}
refineElmValue : ElmValue -> ElmValue
refineElmValue value =
    case value of
        Plain _ ->
            value

        Expandable expandableValue ->
            (case expandableValue of
                ElmSequence sequenceType elmValues ->
                    List.map refineElmValue elmValues |> ElmSequence sequenceType

                ElmType variant elmValues ->
                    case ( variant, elmValues ) of
                        ( "D", [ Expandable (ElmSequence SeqList list) ] ) ->
                            List.filterMap
                                (\a ->
                                    case a of
                                        Expandable (ElmSequence SeqTuple [ key, value2 ]) ->
                                            Just ( refineElmValue key, refineElmValue value2 )

                                        _ ->
                                            Nothing
                                )
                                list
                                |> SeqDict.fromList
                                |> ElmDict

                        _ ->
                            ElmType variant (List.map refineElmValue elmValues)

                ElmRecord fields ->
                    List.map (\( field, value2 ) -> ( field, refineElmValue value2 )) fields |> ElmRecord

                ElmDict list ->
                    SeqDict.toList list
                        |> List.map (\( key, value2 ) -> ( refineElmValue key, refineElmValue value2 ))
                        |> SeqDict.fromList
                        |> ElmDict
            )
                |> Expandable


blockArrowKeys : List (Html.Attribute (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
blockArrowKeys =
    [ Html.Events.preventDefaultOn "keydown" (Json.Decode.oneOf [ decodeArrows, decodeSpace ] |> Json.Decode.map (\_ -> ( NoOp, True )))
    , Html.Attributes.tabindex -1
    ]


{-| -}
modelDiffView :
    SeqDict (List PathNode) CollapsedField
    -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
modelDiffView collapsedFields step previousStep =
    case ( step.cachedElmValue, previousStep.cachedElmValue ) of
        ( Just ok, Just previous ) ->
            Html.div
                []
                [ Effect.TreeView.treeViewDiff treeViewConfig 0 [] collapsedFields previous.diff ok.diff
                , Effect.TreeView.treeView treeViewConfig 0 [] collapsedFields ok.noDiff
                ]

        _ ->
            Html.text "Failed to show frontend model"


{-| What happened in a step, in words.
-}
eventLabel : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> String
eventLabel eventType =
    case eventType of
        TestEvent _ name ->
            name

        UpdateFromFrontendEvent { toBackend } ->
            "UpdateFromFrontend: " ++ Debug.toString toBackend

        UpdateFromBackendEvent { toFrontend } ->
            "UpdateFromBackend: " ++ Debug.toString toFrontend

        BackendUpdateEvent backendMsg _ ->
            "BackendUpdate: " ++ Debug.toString backendMsg

        FrontendUpdateEvent _ frontendMsg _ ->
            "FrontendUpdate: " ++ Debug.toString frontendMsg

        BackendInitEvent _ ->
            "BackendInit"

        FrontendInitEvent { clientId } ->
            "FrontendInitEvent: " ++ Effect.Lamdera.clientIdToString clientId

        CheckStateEvent { checkType } ->
            case checkType of
                CheckFrontendView _ describe ->
                    case describe () of
                        Just description ->
                            "Check frontend view: " ++ description

                        Nothing ->
                            "Check frontend view"

                CheckFrontendState _ ->
                    "Check frontend state"

                CheckState ->
                    "Check global state"

                CheckBackend ->
                    "Check backend"

        UserInputEvent data ->
            case data.inputType of
                UserClicksButton htmlId ->
                    "Click \"" ++ Effect.Browser.Dom.idToString htmlId ++ "\" button"

                UserInputsText htmlId text2 ->
                    "Type \"" ++ text2 ++ "\" into \"" ++ Effect.Browser.Dom.idToString htmlId ++ "\" input"

                UserPressesKey htmlId key options ->
                    "Press "
                        ++ String.join
                            " + "
                            (List.filterMap
                                (\( text2, bool ) ->
                                    if bool then
                                        Just text2

                                    else
                                        Nothing
                                )
                                [ ( "Shift", List.member Key_ShiftHeld options )
                                , ( "Ctrl", List.member Key_CtrlHeld options )
                                , ( "Meta", List.member Key_MetaHeld options )
                                , ( "Alt", List.member Key_AltHeld options )
                                , ( key, True )
                                ]
                            )
                        ++ " key into \""
                        ++ Effect.Browser.Dom.idToString htmlId
                        ++ "\" input"

                UserClicksLink href ->
                    "Press link leading to " ++ href

                UserResizesWindow { width, height } ->
                    "Resize window { width = "
                        ++ String.fromInt width
                        ++ ", height = "
                        ++ String.fromInt height
                        ++ "}"

                UserPointerDownEvent htmlId _ ->
                    "Pointer down on " ++ Effect.Browser.Dom.idToString htmlId

                UserPointerUpEvent htmlId _ ->
                    "Pointer up on " ++ Effect.Browser.Dom.idToString htmlId

                UserPointerEnterEvent htmlId _ ->
                    "Pointer entered " ++ Effect.Browser.Dom.idToString htmlId

                UserPointerLeaveEvent htmlId _ ->
                    "Pointer left " ++ Effect.Browser.Dom.idToString htmlId

                UserPointerOutEvent htmlId _ ->
                    "Pointer out on " ++ Effect.Browser.Dom.idToString htmlId

                UserPointerMoveEvent htmlId _ ->
                    "Pointer moved over " ++ Effect.Browser.Dom.idToString htmlId

                UserPointerOverEvent htmlId _ ->
                    "Pointer over " ++ Effect.Browser.Dom.idToString htmlId

                UserPointerCancelEvent htmlId _ ->
                    "Pointer cancelled on " ++ Effect.Browser.Dom.idToString htmlId

                UserTouchCancelEvent htmlId _ ->
                    "Touch cancelled on " ++ Effect.Browser.Dom.idToString htmlId

                UserTouchStartEvent htmlId _ ->
                    "Touch started on " ++ Effect.Browser.Dom.idToString htmlId

                UserTouchEndEvent htmlId _ ->
                    "Touch ended on " ++ Effect.Browser.Dom.idToString htmlId

                UserTouchMoveEvent htmlId _ ->
                    "Touch moved on " ++ Effect.Browser.Dom.idToString htmlId

                UserMouseDownEvent htmlId _ ->
                    "Mouse down on " ++ Effect.Browser.Dom.idToString htmlId

                UserMouseUpEvent htmlId _ ->
                    "Mouse up on " ++ Effect.Browser.Dom.idToString htmlId

                UserMouseEnterEvent htmlId _ ->
                    "Mouse entered " ++ Effect.Browser.Dom.idToString htmlId

                UserMouseLeaveEvent htmlId _ ->
                    "Mouse left " ++ Effect.Browser.Dom.idToString htmlId

                UserMouseOutEvent htmlId _ ->
                    "Mouse out on " ++ Effect.Browser.Dom.idToString htmlId

                UserMouseMoveEvent htmlId _ ->
                    "Mouse moved over " ++ Effect.Browser.Dom.idToString htmlId

                UserMouseOverEvent htmlId _ ->
                    "Mouse over " ++ Effect.Browser.Dom.idToString htmlId

                UserFocusEvent htmlId ->
                    "Focus set on " ++ Effect.Browser.Dom.idToString htmlId

                UserBlurEvent htmlId ->
                    "Blur (lost focus) on " ++ Effect.Browser.Dom.idToString htmlId

                UserWheelEvent htmlId ->
                    "Scrolled mouse wheel on " ++ Effect.Browser.Dom.idToString htmlId

                UserCustomEvent htmlId _ value ->
                    "Custom event on "
                        ++ Effect.Browser.Dom.idToString htmlId
                        ++ " with "
                        ++ Json.Encode.encode 0 value

        SnapshotEvent data ->
            "Snapshot view with name " ++ data.name

        ManuallySendToBackend data ->
            "Manually created ToBackend: " ++ Debug.toString data.toBackend

        ManuallySendPortEvent data ->
            "Manually triggered \"" ++ data.portName ++ "\" port: " ++ Json.Encode.encode 0 data.value

        ManuallySendPortBytesEvent data ->
            "Manually triggered \"" ++ data.portName ++ "\" port: <" ++ String.fromInt (Bytes.width data.value) ++ " bytes>"

        EffectFailedEvent _ effect ->
            case effect of
                PushUrlFailed ->
                    "Browser.Navigation.pushUrl error"

                ReplaceUrlFailed ->
                    "Browser.Navigation.replaceUrl error"

                HttpRequestFailed ->
                    "Http request error"

                FileSelectFailed ->
                    "File.Select.file error"

                FilesSelectFailed ->
                    "File.Select.files error"

        NavigateBack _ ->
            "Pressed browser navigate back button"

        NavigateForward _ ->
            "Pressed browser navigate forward button"

        SetLatency _ { toBackendLatency, toFrontendLatency } ->
            "Changed network latency toBackend:"
                ++ String.fromFloat toBackendLatency
                ++ "ms toFrontend:"
                ++ String.fromFloat toFrontendLatency
                ++ "ms"

        CollapsableGroupStart name Nothing ->
            "Collapsable group start: " ++ name

        CollapsableGroupStart title (Just { why }) ->
            "Explain: " ++ String.join ". " (List.filter (\text -> text /= "") [ title, why ])

        CollapsableGroupEnd name ->
            "Collapsable group end: " ++ name

        WebsocketSendStringEvent _ (Websocket.Connection _ url) _ ->
            "Websocket sent data from " ++ url

        WebsocketCloseEvent _ (Websocket.Connection _ url) closeEventCode reason ->
            "Websocket to "
                ++ url
                ++ " was closed. Code: "
                ++ (case closeEventCode of
                        Effect.Websocket.NormalClosure ->
                            "NormalClosure"

                        Effect.Websocket.GoingAway ->
                            "GoingAway"

                        Effect.Websocket.ProtocolError ->
                            "ProtocolError"

                        Effect.Websocket.UnsupportedData ->
                            "UnsupportedData"

                        Effect.Websocket.NoStatusReceived ->
                            "NoStatusReceived"

                        Effect.Websocket.AbnormalClosure ->
                            "AbnormalClosure"

                        Effect.Websocket.InvalidFramePayloadData ->
                            "InvalidFramePayloadData"

                        Effect.Websocket.PolicyViolation ->
                            "PolicyViolation"

                        Effect.Websocket.MessageTooBig ->
                            "MessageTooBig"

                        Effect.Websocket.MissingExtension ->
                            "MissingExtension"

                        Effect.Websocket.InternalError ->
                            "InternalError"

                        Effect.Websocket.ServiceRestart ->
                            "ServiceRestart"

                        Effect.Websocket.TryAgainLater ->
                            "TryAgainLater"

                        Effect.Websocket.BadGateway ->
                            "BadGateway"

                        Effect.Websocket.TlsHandshake ->
                            "TlsHandshake"

                        Effect.Websocket.UnknownCode int ->
                            "UnknownCode " ++ String.fromInt int
                   )
                ++ ", reason: "
                ++ reason


{-| What's happening in this step, and the choice between the moment before and after it.
-}
currentStepView : Int -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
currentStepView stepIndex currentStep testView_ =
    let
        moreChecks : List (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        moreChecks =
            foldedChecks stepIndex testView_

        moment : Moment
        moment =
            shownMoment currentStep testView_
    in
    Html.div
        [ class "e2e-now" ]
        [ Html.button
            [ class "e2e-button e2e-play"
            , Html.Attributes.title
                (if testView_.playing /= Nothing then
                    "Pause (space)"

                 else if nextStep 1 testView_ == Nothing then
                    "Play from the start (space)"

                 else
                    "Play from here (space)"
                )
            , Html.Events.onClick PressedPlay
            ]
            (if testView_.playing /= Nothing then
                [ Icon.view 16 Icon.Pause, Html.span [] [ Html.text "Pause" ] ]

             else
                [ Icon.view 16 Icon.Play, Html.span [] [ Html.text "Play" ] ]
            )
        , Html.button
            [ class "e2e-button e2e-speed"
            , Html.Attributes.title "How fast it plays"
            , Html.Attributes.attribute "aria-label" ("Speed: " ++ Effect.Playback.speedName testView_.speed)
            , Html.Events.onClick PressedSpeed
            ]
            [ Html.text (Effect.Playback.speedName testView_.speed) ]
        , Html.button
            [ class "e2e-button e2e-icon-button"
            , Html.Attributes.attribute "aria-label" "Previous step"
            , Html.Attributes.title "Previous step (left or up arrow)"
            , Html.Attributes.disabled (nextStep -1 testView_ == Nothing)
            , Html.Events.onClick (PressedArrowKey ArrowLeft)
            ]
            [ Icon.view 16 Icon.ChevronLeft ]
        , Html.span
            [ class "e2e-count" ]
            [ Html.b [] [ Html.text (stepNumber testView_ stepIndex) ]
            , Html.text (" / " ++ stepNumber testView_ (Array.length testView_.steps - 1))
            ]
        , Html.button
            [ class "e2e-button e2e-icon-button"
            , Html.Attributes.attribute "aria-label" "Next step"
            , Html.Attributes.title "Next step (right or down arrow)"
            , Html.Attributes.disabled (nextStep 1 testView_ == Nothing)
            , Html.Events.onClick (PressedArrowKey ArrowRight)
            ]
            [ Icon.view 16 Icon.ChevronRight ]
        , Html.div
            [ class "e2e-now-text"
            , -- Reading out every step while it plays is more than anyone can listen to
              Html.Attributes.attribute "aria-live"
                (if testView_.playing == Nothing then
                    "polite"

                 else
                    "off"
                )
            , Html.Attributes.title (currentStep :: moreChecks |> List.map (.eventType >> eventLabel) |> String.join "\n")
            ]
            (List.map partView (stepText (headline stepIndex currentStep testView_))
                ++ [ Html.span
                        [ class "e2e-now-more" ]
                        [ Html.text
                            (case List.length moreChecks of
                                0 ->
                                    ""

                                1 ->
                                    " and 1 more check"

                                count ->
                                    " and " ++ String.fromInt count ++ " more checks"
                            )
                        ]
                   ]
            )
        , if effectStepIndex stepIndex testView_ == stepIndex then
            Html.text ""

          else
            choice "Moment"
                [ { label = "Before"
                  , title = "The moment before this step (b)"
                  , isPressed = moment == Before
                  , onPress = PressedMoment Before
                  }
                , { label = "After"
                  , title = "Once this step has had its effect (b)"
                  , isPressed = moment == After
                  , onPress = PressedMoment After
                  }
                ]
        , if testView_.showAllClients || List.length (clientsInTest testView_) < 2 then
            Html.text ""

          else
            Html.button
                [ class "e2e-button", Html.Events.onClick PressedShowAllClients ]
                [ Icon.view 16 Icon.Grid, Html.text "Show everyone" ]
        ]


{-| Checks that come right after each other are one step. "Check global state" doesn't say much, so if there's one that says what it looks for, use that one's words.
-}
headline : Int -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
headline stepIndex event testView_ =
    if describesCheck event || not (isCheck event.eventType) || not (List.isEmpty event.testErrors) then
        event

    else
        List.filter describesCheck (foldedChecks stepIndex testView_) |> List.head |> Maybe.withDefault event


describesCheck : Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
describesCheck event =
    case event.eventType of
        CheckStateEvent { checkType } ->
            case checkType of
                CheckFrontendView _ describe ->
                    describe () /= Nothing

                _ ->
                    False

        _ ->
            False


partView : Part -> Html msg
partView part =
    case part of
        Words text ->
            Html.text text

        Code text ->
            Html.span [ class "e2e-code" ] [ Html.text text ]

        Quoted text ->
            Html.span [ class "e2e-quoted" ] [ Html.text ("“" ++ text ++ "”") ]


{-| The step you get to with the arrow keys
-}
nextStep : Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Maybe Int
nextStep direction testView_ =
    let
        timeline : CurrentTimeline
        timeline =
            currentTimeline testView_.timelineIndex testView_.precomputed.timelines
    in
    if testView_.showAllClients || not testView_.showEveryStep then
        neighbouringStep direction (visibleStepIndex testView_ + direction) testView_

    else if direction > 0 then
        nextTimelineStep False (visibleStepIndex testView_) timeline testView_
            |> Maybe.map Tuple.first

    else
        previousTimelineStep
            True
            False
            (visibleStepIndex testView_)
            timeline
            testView_.steps
            testView_.collapsedGroups
            testView_.precomputed
            |> Maybe.map Tuple.first


{-| The main step before or after this one, also when we're looking at every step.
-}
nextMainStep : Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Maybe Int
nextMainStep direction testView_ =
    let
        precomputed : TestViewPrecomputed
        precomputed =
            testView_.precomputed

        foldedRanges : List CollapsableRange
        foldedRanges =
            if testView_.showEveryStep then
                mainStepRanges testView_.steps

            else
                precomputed.foldedRanges

        stepIndex : Int
        stepIndex =
            visibleStepIndex testView_

        mainStep : Int
        mainStep =
            foldedInto foldedRanges stepIndex
    in
    if direction < 0 && mainStep < stepIndex then
        Just mainStep

    else
        neighbouringStep
            direction
            (mainStep + direction)
            { testView_ | precomputed = { precomputed | foldedRanges = foldedRanges } }


{-| With the main steps, what a step led to is folded into it. This is the last thing it led to, not counting what only happened after more than a second.
-}
effectStepIndex : Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Int
effectStepIndex stepIndex testView_ =
    case
        ( Array.get stepIndex testView_.steps
        , List.filter (\range -> range.startIndex == stepIndex) testView_.precomputed.foldedRanges
        )
    of
        ( Just step, range :: _ ) ->
            if isCheck step.eventType then
                stepIndex

            else
                Array.slice (stepIndex + 1) (range.endIndex + 1) testView_.steps
                    |> Array.foldl
                        (\later index ->
                            if Time.posixToMillis later.time - Time.posixToMillis step.time <= 1000 then
                                index + 1

                            else
                                index
                        )
                        stepIndex

        _ ->
            stepIndex


{-| Someone taps a button: start with the button they're about to tap. For anything else, start with what it did.
-}
shownMoment : Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Moment
shownMoment step testView_ =
    case ( testView_.moment, step.eventType ) of
        ( Just moment, _ ) ->
            moment

        ( Nothing, UserInputEvent _ ) ->
            Before

        ( Nothing, _ ) ->
            After


{-| The step whose screens and models we're looking at
-}
shownStepIndex : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Int
shownStepIndex testView_ =
    let
        stepIndex : Int
        stepIndex =
            visibleStepIndex testView_
    in
    case Array.get stepIndex testView_.steps of
        Just step ->
            case ( Maybe.andThen .shown testView_.playing, shownMoment step testView_ ) of
                ( Just shown, _ ) ->
                    shown

                ( Nothing, Before ) ->
                    stepIndex

                ( Nothing, After ) ->
                    effectStepIndex stepIndex testView_

        Nothing ->
            stepIndex


{-| Which earlier step the model gets compared with: the one you picked, or else the last one before this step.
-}
compareWith : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Maybe Int
compareWith testView_ =
    case ( testView_.diffWithIndex, testView_.showChanges ) of
        ( Just index, _ ) ->
            Just index

        ( Nothing, True ) ->
            let
                timelineStep : Int -> Maybe Int
                timelineStep index =
                    currentStepIndex testView_.timelineIndex index testView_.collapsedGroups testView_.steps testView_.precomputed
            in
            case neighbouringStep -1 (visibleStepIndex testView_ - 1) testView_ of
                Just previous ->
                    let
                        previousIndex : Maybe Int
                        previousIndex =
                            timelineStep (effectStepIndex previous testView_)
                    in
                    if previousIndex == timelineStep (shownStepIndex testView_) then
                        Nothing

                    else
                        previousIndex

                Nothing ->
                    Nothing

        ( Nothing, False ) ->
            Nothing


stepNumber : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Int -> String
stepNumber testView_ stepIndex =
    Array.get stepIndex testView_.precomputed.stepNumbers |> Maybe.withDefault 1 |> String.fromInt


{-| Steps that are folded into another one have the same number as that one. The start and end of a group don't get a number of their own.
-}
stepNumbers : List CollapsableRange -> Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) -> Array Int
stepNumbers foldedRanges steps =
    Array.foldl
        (\step state ->
            let
                number : Int
                number =
                    if isGroupEdge step.eventType || isEventHidden foldedRanges state.index then
                        state.number

                    else
                        state.number + 1
            in
            { index = state.index + 1, number = number, numbers = max 1 number :: state.numbers }
        )
        { index = 0, number = 0, numbers = [] }
        steps
        |> .numbers
        |> List.reverse
        |> Array.fromList


isGroupEdge : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
isGroupEdge eventType =
    case eventType of
        CollapsableGroupStart _ _ ->
            True

        CollapsableGroupEnd _ ->
            True

        _ ->
            False


{-| Sessions usually have a name you gave them in the test, so use that. Someone who opens a second tab or reloads gets a number behind it.
-}
timelineNames : Array CurrentTimeline -> Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) -> SeqDict CurrentTimeline String
timelineNames timelines steps =
    let
        sessions : SeqDict ClientId String
        sessions =
            Array.foldl
                (\step dict ->
                    case step.eventType of
                        FrontendInitEvent { clientId } ->
                            case SeqDict.get clientId step.frontends of
                                Just frontend ->
                                    SeqDict.insert clientId (Effect.Lamdera.sessionIdToString frontend.sessionId) dict

                                Nothing ->
                                    dict

                        _ ->
                            dict
                )
                SeqDict.empty
                steps
    in
    Array.foldl
        (\timeline state ->
            case timeline of
                BackendTimeline ->
                    { state | names = SeqDict.insert timeline "Backend" state.names }

                FrontendTimeline clientId ->
                    let
                        session : String
                        session =
                            SeqDict.get clientId sessions |> Maybe.withDefault (Effect.Lamdera.clientIdToString clientId)

                        count : Int
                        count =
                            SeqDict.get session state.counts |> Maybe.withDefault 0
                    in
                    { counts = SeqDict.insert session (count + 1) state.counts
                    , names =
                        SeqDict.insert
                            timeline
                            (if count == 0 then
                                session

                             else
                                session ++ " " ++ String.fromInt (count + 1)
                            )
                            state.names
                    }
        )
        { counts = SeqDict.empty, names = SeqDict.empty }
        timelines
        |> .names


timelineName : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> CurrentTimeline -> String
timelineName testView_ timeline =
    SeqDict.get timeline testView_.precomputed.timelineNames |> Maybe.withDefault "Backend"


{-| A few words for the step list. The icon next to it already says what kind of step it is, and `eventLabel` has the whole story.
-}
stepText : Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> List Part
stepText event =
    let
        id : HtmlId -> Part
        id htmlId =
            Code ("#" ++ Effect.Browser.Dom.idToString htmlId)
    in
    case event.eventType of
        BackendInitEvent _ ->
            [ Words "Backend starts" ]

        FrontendInitEvent { clientId } ->
            case SeqDict.get clientId event.frontends of
                Just frontend ->
                    [ Words "Open ", Code (urlPath frontend.url) ]

                Nothing ->
                    [ Words "Open the app" ]

        CheckStateEvent { checkType } ->
            case checkType of
                CheckFrontendView _ describe ->
                    case describe () of
                        Just description ->
                            Effect.StepText.fromQuery description

                        Nothing ->
                            [ Words "Check the screen" ]

                _ ->
                    [ Words (eventLabel event.eventType) ]

        CollapsableGroupStart name _ ->
            [ Words name ]

        CollapsableGroupEnd name ->
            [ Words ("End of " ++ name) ]

        UserInputEvent { inputType } ->
            case inputType of
                UserClicksButton htmlId ->
                    [ Words "Click ", id htmlId ]

                UserInputsText htmlId text ->
                    [ Words "Type ", Quoted text, Words " into ", id htmlId ]

                UserClicksLink href ->
                    [ Words "Follow the link to ", Code href ]

                UserResizesWindow { width, height } ->
                    [ Words ("Resize the window to " ++ String.fromInt width ++ "×" ++ String.fromInt height) ]

                UserPointerDownEvent htmlId _ ->
                    [ Words "Pointer down on ", id htmlId ]

                UserPointerUpEvent htmlId _ ->
                    [ Words "Pointer up on ", id htmlId ]

                UserPointerMoveEvent htmlId _ ->
                    [ Words "Pointer moves over ", id htmlId ]

                UserMouseDownEvent htmlId _ ->
                    [ Words "Mouse down on ", id htmlId ]

                UserMouseUpEvent htmlId _ ->
                    [ Words "Mouse up on ", id htmlId ]

                UserFocusEvent htmlId ->
                    [ Words "Focus ", id htmlId ]

                UserBlurEvent htmlId ->
                    [ Words "Leave ", id htmlId ]

                UserCustomEvent htmlId "submit" _ ->
                    [ Words "Submit ", id htmlId ]

                UserCustomEvent htmlId eventName _ ->
                    [ Words "Trigger ", Quoted eventName, Words " on ", id htmlId ]

                _ ->
                    [ Words (eventLabel event.eventType) ]

        _ ->
            [ Words (eventLabel event.eventType) ]


urlPath : Url -> String
urlPath url =
    url.path
        ++ (case url.query of
                Just query ->
                    "?" ++ query

                Nothing ->
                    ""
           )
        ++ (case url.fragment of
                Just fragment ->
                    "#" ++ fragment

                Nothing ->
                    ""
           )


stepIcon : Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Icon
stepIcon event =
    case event.eventType of
        UserInputEvent { inputType } ->
            case inputType of
                UserInputsText _ _ ->
                    Icon.TextCursor

                UserPressesKey _ _ _ ->
                    Icon.Keyboard

                UserClicksLink _ ->
                    Icon.Link

                UserResizesWindow _ ->
                    Icon.Phone

                UserCustomEvent _ _ _ ->
                    Icon.Bolt

                _ ->
                    Icon.Pointer

        CheckStateEvent _ ->
            Icon.Eye

        FrontendInitEvent _ ->
            Icon.Phone

        BackendInitEvent _ ->
            Icon.Server

        SnapshotEvent _ ->
            Icon.Camera

        TestEvent _ _ ->
            Icon.Flag

        ManuallySendToBackend _ ->
            Icon.Bolt

        ManuallySendPortEvent _ ->
            Icon.Bolt

        ManuallySendPortBytesEvent _ ->
            Icon.Bolt

        WebsocketSendStringEvent _ _ _ ->
            Icon.Bolt

        WebsocketCloseEvent _ _ _ _ ->
            Icon.Bolt

        EffectFailedEvent _ _ ->
            Icon.Warning

        NavigateBack _ ->
            Icon.ArrowLeft

        NavigateForward _ ->
            Icon.ArrowRight

        SetLatency _ _ ->
            Icon.Signal

        CollapsableGroupStart _ _ ->
            Icon.ChevronDown

        CollapsableGroupEnd _ ->
            Icon.Dot

        BackendUpdateEvent _ _ ->
            if event.isFromTimer then
                Icon.Clock

            else
                Icon.Dot

        FrontendUpdateEvent _ _ _ ->
            if event.isFromTimer then
                Icon.Clock

            else
                Icon.Dot

        UpdateFromFrontendEvent _ ->
            Icon.Dot

        UpdateFromBackendEvent _ ->
            Icon.Dot


{-| The row in the step list that the step is in: its own, or the one of the step or collapsed group it's folded into.
-}
selectedRow : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Int -> Int
selectedRow testView_ stepIndex =
    foldedInto (collapsedRanges testView_.collapsedGroups testView_.precomputed) stepIndex


stepsPanel : Int -> Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
stepsPanel width stepIndex testView_ =
    Html.aside
        [ class "e2e-panel e2e-panel-steps"
        , Html.Attributes.attribute "aria-label" "Steps"
        , Html.Attributes.style "width" (px width)
        ]
        [ Html.div
            [ class "e2e-panel-top" ]
            [ choice "Which steps"
                [ { label = "Main steps"
                  , title = "What people did, what was checked, and what happened by itself (e)"
                  , isPressed = not testView_.showEveryStep
                  , onPress = PressedShowEveryStep False
                  }
                , { label = "Every step"
                  , title = "Every update of every client and the backend (e)"
                  , isPressed = testView_.showEveryStep
                  , onPress = PressedShowEveryStep True
                  }
                ]
            ]
        , Html.ol
            (class "e2e-list" :: Html.Attributes.id stepListId :: blockArrowKeys)
            (stepRows stepIndex testView_)
        ]


{-| Showing every step can mean thousands of them, so only the ones around the current step are in the list.
-}
stepRowsPerPage : number
stepRowsPerPage =
    100


stepRows : Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> List (Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
stepRows stepIndex testView_ =
    let
        ranges : List CollapsableRange
        ranges =
            collapsedRanges testView_.collapsedGroups testView_.precomputed

        selected : Int
        selected =
            selectedRow testView_ stepIndex

        visible : List ( Int, Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
        visible =
            Array.toIndexedList testView_.steps
                |> List.filter
                    (\( index, event ) ->
                        case event.eventType of
                            CollapsableGroupEnd _ ->
                                False

                            _ ->
                                not (isEventHidden ranges index)
                    )

        rowCount : Int
        rowCount =
            List.length visible

        page : Int
        page =
            List.length (List.filter (\( index, _ ) -> index < selected) visible) // stepRowsPerPage

        ( from, to ) =
            if rowCount <= stepRowsPerPage * 3 then
                ( 0, rowCount )

            else
                ( max 0 ((page - 1) * stepRowsPerPage), min rowCount ((page + 2) * stepRowsPerPage) )

        jumpTo : Int -> String -> List (Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
        jumpTo row label =
            case getAt row visible of
                Just ( index, _ ) ->
                    [ Html.li [ class "e2e-more" ]
                        [ Html.button [ class "e2e-button", Html.Events.onClick (PressedStep index) ] [ Html.text label ] ]
                    ]

                Nothing ->
                    []
    in
    (if from > 0 then
        jumpTo (from - 1) (String.fromInt from ++ " earlier steps")

     else
        []
    )
        ++ (List.drop from visible
                |> List.take (to - from)
                |> List.foldl
                    (\( index, event ) state ->
                        let
                            headline2 : Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                            headline2 =
                                headline index event testView_

                            timeline : CurrentTimeline
                            timeline =
                                eventTypeToTimelineType headline2.eventType

                            delay : Maybe String
                            delay =
                                case state.previous of
                                    Just previous ->
                                        if testView_.showEveryStep then
                                            Nothing

                                        else
                                            Effect.StepText.later (Time.posixToMillis event.time - Time.posixToMillis previous.time)

                                    Nothing ->
                                        Nothing

                            depth : Int
                            depth =
                                List.length
                                    (List.filter
                                        (\range -> range.startIndex < index && index < range.endIndex)
                                        testView_.precomputed.collapsableGroupRanges
                                    )
                        in
                        { previous = Just event
                        , timeline =
                            if isGroupEdge event.eventType then
                                state.timeline

                            else
                                Just timeline
                        , rows =
                            (case event.eventType of
                                CollapsableGroupStart _ _ ->
                                    groupRowView (index == selected) depth index event testView_

                                _ ->
                                    Html.Lazy.lazy7
                                        stepRowView
                                        (index == selected)
                                        depth
                                        (stepNumber testView_ index)
                                        (if state.timeline == Just timeline then
                                            ""

                                         else
                                            timelineName testView_ timeline
                                        )
                                        index
                                        (List.length (foldedChecks index testView_))
                                        headline2
                            )
                                :: (case delay of
                                        Just delay2 ->
                                            Html.li [ class "e2e-later" ] [ Html.text delay2 ] :: state.rows

                                        Nothing ->
                                            state.rows
                                   )
                        }
                    )
                    { previous = Nothing, timeline = Nothing, rows = [] }
                |> .rows
                |> List.reverse
           )
        ++ (if to < rowCount then
                jumpTo to (String.fromInt (rowCount - to) ++ " later steps")

            else
                []
           )


rowAttributes : Bool -> Int -> Int -> List (Html.Attribute msg)
rowAttributes isSelected depth index =
    Html.Attributes.id (stepRowId index)
        :: Html.Attributes.style "padding-left" (px (4 + 16 * depth))
        :: (if isSelected then
                [ Html.Attributes.attribute "aria-current" "step" ]

            else
                []
           )


stepRowView : Bool -> Int -> String -> String -> Int -> Int -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
stepRowView isSelected depth number who index moreChecks event =
    let
        hasErrors : Bool
        hasErrors =
            not (List.isEmpty event.testErrors)

        parts : List Part
        parts =
            stepText event
    in
    Html.li
        []
        [ Html.button
            (Html.Attributes.classList
                [ ( "e2e-step", True )
                , ( "e2e-step-check", isCheck event.eventType )
                , ( "e2e-failed", hasErrors )
                ]
                :: Html.Attributes.title (Effect.StepText.toString parts)
                :: Html.Events.onClick (PressedStep index)
                :: rowAttributes isSelected depth index
            )
            [ Html.span [ class "e2e-step-number" ] [ Html.text number ]
            , Html.span
                [ class "e2e-step-icon" ]
                [ Icon.view 14
                    (if hasErrors then
                        Icon.Cross

                     else
                        stepIcon event
                    )
                ]
            , Html.span
                [ class "e2e-step-text" ]
                (List.map partView parts
                    ++ (if moreChecks == 0 then
                            []

                        else
                            [ Html.text (" +" ++ String.fromInt moreChecks) ]
                       )
                )
            , Html.span [ class "e2e-step-who" ] [ Html.text who ]
            ]
        ]


groupRowView : Bool -> Int -> Int -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
groupRowView isSelected depth index event testView_ =
    let
        ( name, why ) =
            case event.eventType of
                CollapsableGroupStart title (Just explanation) ->
                    ( title, Just explanation.why )

                CollapsableGroupStart title Nothing ->
                    ( title, Nothing )

                _ ->
                    ( "", Nothing )

        isCollapsed : Bool
        isCollapsed =
            SeqSet.member index testView_.collapsedGroups

        ( lastNumber, hasErrors ) =
            case List.filter (\range -> range.startIndex == index) testView_.precomputed.collapsableGroupRanges of
                range :: _ ->
                    ( Array.get range.endIndex testView_.precomputed.stepNumbers |> Maybe.withDefault 0
                    , Array.slice range.startIndex range.endIndex testView_.steps
                        |> Array.toList
                        |> List.any (\step -> not (List.isEmpty step.testErrors))
                    )

                [] ->
                    ( 0, False )

        count : Int
        count =
            lastNumber - (Array.get index testView_.precomputed.stepNumbers |> Maybe.withDefault 0)
    in
    Html.li
        []
        [ Html.button
            (Html.Attributes.classList [ ( "e2e-step", True ), ( "e2e-group", True ), ( "e2e-failed", hasErrors && isCollapsed ) ]
                :: Html.Attributes.attribute "aria-expanded" (boolToString (not isCollapsed))
                :: Html.Attributes.title (Maybe.withDefault name why)
                :: Html.Events.onClick
                    (if why /= Nothing && not isSelected then
                        -- It's a chapter, so go there first
                        PressedStep index

                     else
                        PressedToggleGroup index
                    )
                :: rowAttributes isSelected depth index
            )
            [ Html.span [] []
            , Html.span
                [ class "e2e-step-icon" ]
                [ Icon.view 14
                    (if isCollapsed then
                        Icon.ChevronRight

                     else
                        Icon.ChevronDown
                    )
                ]
            , Html.span [ class "e2e-step-text" ] [ Html.text name ]
            , Html.span
                [ class "e2e-step-who" ]
                [ Html.text
                    (if count == 1 then
                        "1 step"

                     else
                        String.fromInt count ++ " steps"
                    )
                ]
            ]
        ]


{-| -}
type alias TimelineViewData toBackend frontendMsg frontendModel toFrontend backendMsg backendModel =
    { events : List (Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    , columnStart : Int
    , columnEnd : Int
    , rowIndex : Int
    }


{-| -}
unselectedTimelineColor : String
unselectedTimelineColor =
    "#8490a5"


timelineArrow : Int -> Int -> Int -> Int -> Html msg
timelineArrow rowIndexStart rowIndexEnd startIndex endIndex =
    let
        xA =
            startIndex * timelineColumnWidth + timelineColumnWidth // 2 |> toFloat

        yA =
            rowIndexStart * timelineRowHeight + timelineRowHeight // 4 |> toFloat

        xB_ =
            endIndex * timelineColumnWidth + timelineColumnWidth // 2 |> toFloat

        yB_ =
            rowIndexEnd * timelineRowHeight + timelineRowHeight // 4 |> toFloat

        length =
            (xB_ - xA) ^ 2 + (yB_ - yA) ^ 2 |> sqrt

        length2 =
            (length - 4) / length

        xB =
            length2 * (xB_ - xA) + xA

        yB =
            length2 * (yB_ - yA) + yA

        lineLength =
            (xB - xA) ^ 2 + (yB - yA) ^ 2 |> sqrt

        offset =
            (lineLength - 6) / lineLength

        xC =
            offset * (xB - xA) + xA

        yC =
            offset * (yB - yA) + yA

        arrowWidthScalar =
            0.666

        xD =
            -(yB - yC) * arrowWidthScalar + xC

        yD =
            (xB - xC) * arrowWidthScalar + yC

        xF =
            (yB - yC) * arrowWidthScalar + xC

        yF =
            -(xB - xC) * arrowWidthScalar + yC

        maxX =
            max xA xB + 10

        maxY =
            max yA yB + 10
    in
    Html.div
        [ Html.Attributes.class ("e2e-timeline-row" ++ String.fromInt rowIndexStart) ]
        [ Svg.svg
            [ Svg.Attributes.width (String.fromFloat maxX)
            , Svg.Attributes.height (String.fromFloat maxY)
            , "0 0 " ++ String.fromFloat maxX ++ " " ++ String.fromFloat maxY |> Svg.Attributes.viewBox
            , Html.Attributes.style "position" "absolute"
            , Html.Attributes.style "top" (px timelineViewYOffset)
            , Html.Attributes.style "pointer-events" "none"
            ]
            [ Svg.line
                [ Svg.Attributes.x1 (String.fromFloat xA)
                , Svg.Attributes.y1 (String.fromFloat yA)
                , Svg.Attributes.x2 (String.fromFloat xC)
                , Svg.Attributes.y2 (String.fromFloat yC)
                , Svg.Attributes.width "20"
                , Html.Attributes.style "stroke" "currentColor"
                , Html.Attributes.style "stroke-width" "2"
                ]
                []
            , Svg.polygon
                [ Html.Attributes.style "fill" "currentColor"
                , (String.fromFloat xD ++ "," ++ String.fromFloat yD)
                    ++ " "
                    ++ (String.fromFloat xB ++ "," ++ String.fromFloat yB)
                    ++ " "
                    ++ (String.fromFloat xF ++ "," ++ String.fromFloat yF)
                    |> Svg.Attributes.points
                ]
                []
            ]
        ]


eventToArrows :
    SeqDict CurrentTimeline { a | rowIndex : Int }
    -> List CollapsableRange
    -> Int
    -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Int
    -> List (Html msg)
eventToArrows timelines collapsedRanges2 adjustedColumnIndex event rowIndex =
    case event.eventType of
        FrontendUpdateEvent _ _ _ ->
            []

        UpdateFromBackendEvent data ->
            [ timelineArrow
                0
                rowIndex
                (adjustColumnIndex collapsedRanges2 data.stepIndex)
                adjustedColumnIndex
            ]

        UpdateFromFrontendEvent data ->
            case SeqDict.get (FrontendTimeline data.clientId) timelines of
                Just timeline ->
                    [ timelineArrow
                        timeline.rowIndex
                        rowIndex
                        (adjustColumnIndex collapsedRanges2 data.stepIndex)
                        adjustedColumnIndex
                    ]

                Nothing ->
                    []

        BackendUpdateEvent _ _ ->
            []

        TestEvent _ _ ->
            []

        BackendInitEvent _ ->
            []

        FrontendInitEvent _ ->
            []

        CheckStateEvent _ ->
            []

        UserInputEvent _ ->
            []

        SnapshotEvent _ ->
            []

        ManuallySendToBackend _ ->
            []

        ManuallySendPortEvent _ ->
            []

        ManuallySendPortBytesEvent _ ->
            []

        EffectFailedEvent _ _ ->
            []

        NavigateBack _ ->
            []

        NavigateForward _ ->
            []

        SetLatency _ _ ->
            []

        CollapsableGroupStart _ _ ->
            []

        CollapsableGroupEnd _ ->
            []

        WebsocketSendStringEvent _ _ _ ->
            []

        WebsocketCloseEvent _ _ _ _ ->
            []


{-| -}
addTimelineEvent :
    TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List CollapsableRange
    -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    ->
        { columnIndex : Int
        , dict : SeqDict CurrentTimeline (TimelineViewData toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        }
    ->
        { columnIndex : Int
        , dict : SeqDict CurrentTimeline (TimelineViewData toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
        }
addTimelineEvent testView2 collapsedRanges2 event state =
    let
        adjustedColumnIndex : Int
        adjustedColumnIndex =
            adjustColumnIndex collapsedRanges2 state.columnIndex

        -- Folded checks still get an icon, so that a single column shows every client that was checked
        isHidden : Bool
        isHidden =
            if isCheck event.eventType && not testView2.showEveryStep then
                isEventHidden (collapsedGroupRanges testView2.collapsedGroups testView2.precomputed) state.columnIndex

            else
                isEventHidden collapsedRanges2 state.columnIndex
    in
    { columnIndex = state.columnIndex + 1
    , dict =
        SeqDict.update
            (eventTypeToTimelineType event.eventType)
            (\maybeTimeline ->
                (case maybeTimeline of
                    Just timeline ->
                        { events =
                            if isHidden then
                                timeline.events

                            else
                                eventToArrows
                                    state.dict
                                    collapsedRanges2
                                    adjustedColumnIndex
                                    event
                                    timeline.rowIndex
                                    ++ eventIcon
                                        state.dict
                                        testView2
                                        event
                                        collapsedRanges2
                                        adjustedColumnIndex
                                        state.columnIndex
                                        timeline.rowIndex
                                    ++ timeline.events
                        , columnStart = timeline.columnStart
                        , columnEnd = adjustedColumnIndex
                        , rowIndex = timeline.rowIndex
                        }

                    Nothing ->
                        let
                            rowIndex : Int
                            rowIndex =
                                SeqDict.size state.dict
                        in
                        { events =
                            if isHidden then
                                []

                            else
                                eventToArrows state.dict collapsedRanges2 adjustedColumnIndex event rowIndex
                                    ++ eventIcon
                                        state.dict
                                        testView2
                                        event
                                        collapsedRanges2
                                        adjustedColumnIndex
                                        state.columnIndex
                                        rowIndex
                        , columnStart = adjustedColumnIndex
                        , columnEnd = adjustedColumnIndex
                        , rowIndex = rowIndex
                        }
                )
                    |> Just
            )
            state.dict
    }


isEventHidden : List CollapsableRange -> Int -> Bool
isEventHidden collapsedRanges2 columnIndex =
    List.any
        (\range -> range.startIndex < columnIndex && columnIndex <= range.endIndex)
        collapsedRanges2


adjustColumnIndex : List CollapsableRange -> Int -> Int
adjustColumnIndex collapsedRanges2 columnIndex2 =
    List.foldl
        (\range value ->
            if range.startIndex <= columnIndex2 && columnIndex2 <= range.endIndex then
                value - (columnIndex2 - range.startIndex)

            else if columnIndex2 > range.endIndex then
                value - (range.endIndex - range.startIndex)

            else
                value
        )
        columnIndex2
        collapsedRanges2


{-| -}
timelineRowHeight : number
timelineRowHeight =
    26


{-| Everything that's hidden right now: collapsed groups, and steps that are folded into the main step they follow from.
-}
collapsedRanges : SeqSet Int -> TestViewPrecomputed -> List CollapsableRange
collapsedRanges collapsedGroups precomputed =
    let
        groups : List CollapsableRange
        groups =
            collapsedGroupRanges collapsedGroups precomputed
    in
    groups
        ++ List.filter
            (\range ->
                List.any
                    (\group2 -> group2.startIndex <= range.startIndex && range.startIndex < group2.endIndex)
                    groups
                    |> not
            )
            precomputed.foldedRanges


collapsedGroupRanges : SeqSet Int -> TestViewPrecomputed -> List CollapsableRange
collapsedGroupRanges collapsedGroups precomputed =
    let
        list : List CollapsableRange
        list =
            List.filter
                (\range -> SeqSet.member range.startIndex collapsedGroups)
                precomputed.collapsableGroupRanges
    in
    List.filter
        (\range ->
            List.any
                (\otherRange -> otherRange.startIndex < range.startIndex && range.startIndex < otherRange.endIndex)
                list
                |> not
        )
        list


{-| The step that this one is folded into, or the step itself if it isn't folded.
-}
foldedInto : List CollapsableRange -> Int -> Int
foldedInto foldedRanges stepIndex =
    List.filter (\range -> range.startIndex < stepIndex && stepIndex <= range.endIndex) foldedRanges
        |> List.head
        |> Maybe.map .startIndex
        |> Maybe.withDefault stepIndex


{-| Checks that are folded into the check in this step.
-}
foldedChecks :
    Int
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
foldedChecks stepIndex testView_ =
    case List.filter (\range -> range.startIndex == stepIndex) testView_.precomputed.foldedRanges of
        range :: _ ->
            Array.slice (range.startIndex + 1) (range.endIndex + 1) testView_.steps
                |> Array.toList
                |> List.filter (\event -> isCheck event.eventType)

        [] ->
            []


isCheck : EventType toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
isCheck eventType =
    case eventType of
        CheckStateEvent _ ->
            True

        _ ->
            False


timelineView : Int -> Int -> Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
timelineView windowWidth height stepIndex testView_ =
    let
        namesWidth : number
        namesWidth =
            104

        currentTimeline_ : CurrentTimeline
        currentTimeline_ =
            currentTimeline testView_.timelineIndex testView_.precomputed.timelines
    in
    Html.div
        [ class "e2e-timeline", Html.Attributes.style "height" (px height) ]
        [ timelineCss
        , Html.div
            [ class "e2e-timeline-names", Html.Attributes.style "height" (px (timelineHeight testView_.precomputed)) ]
            (List.map
                (\( timelineType, timeline ) ->
                    Html.button
                        [ class "e2e-timeline-name"
                        , Html.Attributes.style "top" (px (timeline.rowIndex * timelineRowHeight))
                        , Html.Attributes.attribute "aria-pressed" (boolToString (currentTimeline_ == timelineType))
                        , Html.Attributes.title (timelineName testView_ timelineType)
                        , Html.Events.onClick (PressedTimeline timelineType)
                        ]
                        [ Html.text (timelineName testView_ timelineType) ]
                )
                testView_.timelineViewData
            )
        , Html.Lazy.lazy7
            timelineViewHelper
            testView_.collapsedGroups
            (windowWidth - namesWidth)
            testView_.timelineIndex
            stepIndex
            testView_.precomputed
            testView_.timelineViewData
            (if testView_.showModel then
                testView_.diffWithIndex

             else
                Nothing
            )
        ]


{-| One row for each timeline, and one for groups if there are any.
-}
timelineHeight : TestViewPrecomputed -> Int
timelineHeight precomputed =
    (Array.length precomputed.timelines
        + (if List.isEmpty precomputed.collapsableGroupRanges then
            0

           else
            1
          )
    )
        * timelineRowHeight
        + timelineViewYOffset


timelineEventsView : Int -> List ( CurrentTimeline, TimelineViewData toBackend frontendMsg frontendModel toFrontend backendMsg backendModel ) -> List (Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
timelineEventsView timelineIndex timelineViewData2 =
    let
        maxColumnEnd : Int
        maxColumnEnd =
            List.map (\( _, timeline ) -> timeline.columnEnd) timelineViewData2 |> List.maximum |> Maybe.withDefault 0
    in
    List.concatMap
        (\( timelineType, timeline ) ->
            [ horizontalLine
                timeline.columnStart
                (case timelineType of
                    FrontendTimeline _ ->
                        timeline.columnEnd

                    BackendTimeline ->
                        maxColumnEnd
                )
                timeline.rowIndex
                (if timelineIndex == timeline.rowIndex then
                    "white"

                 else
                    unselectedTimelineColor
                )
            , Html.div
                [ Html.Attributes.style
                    "color"
                    (if timelineIndex == timeline.rowIndex then
                        "white"

                     else
                        unselectedTimelineColor
                    )
                ]
                [ Html.Lazy.lazy timelineEventsViewHelper timeline.events ]
            ]
        )
        timelineViewData2


timelineViewHelper :
    SeqSet Int
    -> Int
    -> Int
    -> Int
    -> TestViewPrecomputed
    -> List ( CurrentTimeline, TimelineViewData toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
    -> Maybe Int
    -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
timelineViewHelper collapsedGroups timelineWidth timelineIndex stepIndex precomputed timelineViewData2 diffWithIndex =
    let
        collapsedRanges2 : List CollapsableRange
        collapsedRanges2 =
            collapsedRanges collapsedGroups precomputed

        height : Int
        height =
            timelineHeight precomputed

        column : Html.Attribute msg -> Int -> Html msg
        column color stepIndex2 =
            Html.div
                [ Html.Attributes.style "left" (px (adjustColumnIndex collapsedRanges2 stepIndex2 * timelineColumnWidth))
                , Html.Attributes.style "width" (px timelineColumnWidth)
                , Html.Attributes.style "height" (px height)
                , Html.Attributes.style "position" "absolute"
                , Html.Attributes.style "pointer-events" "none"
                , color
                ]
                []
    in
    dynamicTimelineCss (List.length timelineViewData2) timelineIndex
        :: (case diffWithIndex of
                Just previousStep ->
                    column Effect.TreeView.oldColor previousStep

                Nothing ->
                    Html.div [] []
           )
        :: column (Html.Attributes.style "background-color" "#2c5a72") stepIndex
        :: timelineEventsView timelineIndex timelineViewData2
        |> timelineViewContainer timelineWidth height


horizontalLine : Int -> Int -> Int -> String -> Html msg
horizontalLine columnStart columnEnd rowIndex color =
    Html.div
        [ Html.Attributes.style "position" "absolute"
        , Html.Attributes.style "left" (px (columnStart * timelineColumnWidth + timelineColumnWidth // 2))
        , Html.Attributes.style "top" (px (rowIndex * timelineRowHeight + 7 + timelineViewYOffset))
        , Html.Attributes.style "height" "2px"
        , Html.Attributes.style "pointer-events" "none"
        , Html.Attributes.style
            "width"
            (px ((columnEnd - columnStart) * timelineColumnWidth + timelineColumnWidth // 4))
        , Html.Attributes.style "background-color" color
        ]
        []


timelineViewYOffset : number
timelineViewYOffset =
    5


timelineEventsViewHelper : List (Html msg) -> Html msg
timelineEventsViewHelper events =
    Html.div [] events


timelineViewContainer : Int -> Int -> List (Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)) -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
timelineViewContainer timelineWidth height items =
    Html.div
        [ class "e2e-timeline-events"
        , Html.Attributes.style "width" (px timelineWidth)
        , Html.Attributes.style "height" (px height)
        , Html.Attributes.style "position" "relative"
        , Html.Attributes.style "overflow-x" "auto"
        , Html.Attributes.style "overflow-y" "clip"
        , Html.Events.preventDefaultOn "keydown" (decodeArrows |> Json.Decode.map (\_ -> ( NoOp, True )))
        , Html.Attributes.tabindex -1
        , Html.Attributes.style "flex" "none"
        , Html.Attributes.id timelineContainerId
        , Html.Attributes.style "color" unselectedTimelineColor
        , Html.Events.on
            "click"
            (Json.Decode.map3
                (PressedTimelineEvent LeftMouseButton)
                (Json.Decode.field "x" Json.Decode.float)
                (Json.Decode.field "y" Json.Decode.float)
                (Json.Decode.at [ "target", "scrollLeft" ] Json.Decode.float)
            )
        , Html.Events.preventDefaultOn
            "contextmenu"
            (Json.Decode.map3
                (\x y left -> ( PressedTimelineEvent RightMouseButton x y left, True ))
                (Json.Decode.field "x" Json.Decode.float)
                (Json.Decode.field "y" Json.Decode.float)
                (Json.Decode.at [ "target", "scrollLeft" ] Json.Decode.float)
            )
        ]
        [ Html.div [ Html.Attributes.id timelineInnerContainerId ] items ]


{-| -}
timelineContainerId : String
timelineContainerId =
    "e2e-timelineContainer"


timelineInnerContainerId : String
timelineInnerContainerId =
    "e2e-timelineInnerContainer"


{-| -}
hasToBackendCmds : Command FrontendOnly toBackend frontendMsg -> Bool
hasToBackendCmds cmd =
    case cmd of
        Batch commands ->
            List.any hasToBackendCmds commands

        SendToBackend _ ->
            True

        _ ->
            False


{-| -}
hasToFrontendCmds :
    Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Command BackendOnly toFrontend backendMsg
    -> Set String
hasToFrontendCmds event cmd =
    case cmd of
        Batch commands ->
            List.foldl (\cmd2 set -> Set.union set (hasToFrontendCmds event cmd2)) Set.empty commands

        SendToFrontend (Effect.Internal.ClientId clientId) _ ->
            if SeqDict.member (Effect.Lamdera.clientIdFromString clientId) event.frontends then
                Set.singleton clientId

            else
                Set.empty

        SendToFrontends (Effect.Internal.SessionId sessionId) _ ->
            SeqDict.toList event.frontends
                |> List.filterMap
                    (\( clientId, frontend ) ->
                        if Effect.Lamdera.sessionIdToString frontend.sessionId == sessionId then
                            Just (Effect.Lamdera.clientIdToString clientId)

                        else
                            Nothing
                    )
                |> Set.fromList

        Broadcast _ ->
            SeqDict.keys event.frontends |> List.map Effect.Lamdera.clientIdToString |> Set.fromList

        _ ->
            Set.empty


{-| -}
timelineEventId : String
timelineEventId =
    "currentEvent123"


{-| -}
px : Int -> String
px value =
    String.fromInt value ++ "px"


{-| -}
timelineCss : Html msg
timelineCss =
    Html.node "style"
        []
        [ Html.text
            """
.e2e-circle {
    width: 8px;
    height: 8px;
    margin: 3px;
    border-radius: 8px;
    pointer-events: none;
    position: absolute;
    background-color: currentColor;
}
.e2e-big-circle {
    width: 12px;
    height: 12px;
    margin: 1px;
    border-radius: 8px;
    pointer-events: none;
    position: absolute;
    background-color: currentColor;
}
    """
        ]


dynamicTimelineCss : Int -> Int -> Html msg
dynamicTimelineCss timelineCount selectedTimeline =
    Html.node "style"
        []
        [ List.range 0 (timelineCount - 1)
            |> List.map
                (\index ->
                    ".e2e-timeline-row"
                        ++ String.fromInt index
                        ++ " {"
                        ++ (if selectedTimeline == index then
                                "color: white;}"

                            else
                                "}"
                           )
                )
            |> String.join "\n"
            |> Html.text
        ]


{-| -}
timelineColumnWidth : number
timelineColumnWidth =
    16


eventIcon :
    SeqDict CurrentTimeline (TimelineViewData toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List CollapsableRange
    -> Int
    -> Int
    -> Int
    -> List (Html msg)
eventIcon timelines testView2 event collapsedRanges2 adjustedColumIndex columnIndex rowIndex =
    let
        left : Int
        left =
            adjustedColumIndex * timelineColumnWidth

        top : Int
        top =
            rowIndex * timelineRowHeight + 1 + timelineViewYOffset
    in
    (case event.eventType of
        CollapsableGroupStart _ _ ->
            let
                isCollapsed : Bool
                isCollapsed =
                    SeqSet.member columnIndex testView2.collapsedGroups
            in
            (case List.filter (\a -> a.startIndex == columnIndex) testView2.precomputed.collapsableGroupRanges of
                head :: _ ->
                    if isCollapsed then
                        countCollapsedEvents collapsedRanges2 timelines adjustedColumIndex head testView2

                    else
                        [ horizontalLine
                            adjustedColumIndex
                            (adjustColumnIndex collapsedRanges2 head.endIndex)
                            (Array.length testView2.precomputed.timelines)
                            "#a5afc0"
                        ]

                [] ->
                    []
            )
                ++ [ timelineIcon
                        (if isCollapsed then
                            Icon.ChevronRight

                         else
                            Icon.ChevronDown
                        )
                        left
                        (Array.length testView2.precomputed.timelines * timelineRowHeight + 1 + timelineViewYOffset)
                   ]

        CollapsableGroupEnd _ ->
            let
                height =
                    6
            in
            [ Html.div
                [ Html.Attributes.style "position" "absolute"
                , Html.Attributes.style "left" (px (left + 1 + timelineColumnWidth // 2))
                , Html.Attributes.style "top" (px (Array.length testView2.precomputed.timelines * timelineRowHeight + 7 - height + timelineViewYOffset))
                , Html.Attributes.style "height" (px height)
                , Html.Attributes.style "pointer-events" "none"
                , Html.Attributes.style "width" "2px"
                , Html.Attributes.style "background-color" "#a5afc0"
                ]
                []
            ]

        _ ->
            case stepIcon event of
                Icon.Dot ->
                    [ timelineDot left top ]

                Icon.Clock ->
                    if testView2.showEveryStep then
                        -- Most of the steps are timers, so they shouldn't stand out here
                        [ timelineDot left top ]

                    else
                        [ timelineIcon Icon.Clock left top ]

                icon ->
                    [ timelineIcon icon left top ]
    )
        ++ (if List.isEmpty event.testErrors then
                []

            else
                [ errorMark left top ]
           )


timelineDot : Int -> Int -> Html msg
timelineDot left top =
    Html.div
        [ Html.Attributes.style "left" (px (left + 1))
        , Html.Attributes.style "top" (px top)
        , class "e2e-circle"
        ]
        []


timelineIcon : Icon -> Int -> Int -> Html msg
timelineIcon icon left top =
    Html.div
        [ class "e2e-mark", Html.Attributes.style "left" (px (left + 1)), Html.Attributes.style "top" (px top) ]
        [ Icon.view 14 icon ]


errorMark : Int -> Int -> Html msg
errorMark left top =
    Html.div
        [ class "e2e-mark e2e-failed", Html.Attributes.style "left" (px (left + 1)), Html.Attributes.style "top" (px top) ]
        [ Icon.view 14 Icon.Cross ]


countCollapsedEvents :
    List CollapsableRange
    -> SeqDict CurrentTimeline (TimelineViewData toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> Int
    -> CollapsableRange
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List (Html msg)
countCollapsedEvents collapsedRanges2 existingTimelines adjustedColumIndex range testView2 =
    List.foldl
        (\event timelines ->
            case event.eventType of
                CollapsableGroupStart _ _ ->
                    timelines

                CollapsableGroupEnd _ ->
                    timelines

                _ ->
                    let
                        noErrors : Bool
                        noErrors =
                            List.isEmpty event.testErrors
                    in
                    SeqDict.update
                        (eventTypeToTimelineType event.eventType)
                        (\maybeTimeline ->
                            (case maybeTimeline of
                                Just timeline ->
                                    { arrows =
                                        eventToArrows
                                            timelines
                                            collapsedRanges2
                                            adjustedColumIndex
                                            event
                                            timeline.rowIndex
                                            ++ timeline.arrows
                                    , rowIndex = timeline.rowIndex
                                    , eventCount = timeline.eventCount + 1
                                    , noErrors = noErrors && timeline.noErrors
                                    }

                                Nothing ->
                                    let
                                        rowIndex : Int
                                        rowIndex =
                                            SeqDict.size timelines
                                    in
                                    { arrows =
                                        eventToArrows
                                            timelines
                                            collapsedRanges2
                                            adjustedColumIndex
                                            event
                                            rowIndex
                                    , rowIndex = rowIndex
                                    , eventCount = 1
                                    , noErrors = noErrors
                                    }
                            )
                                |> Just
                        )
                        timelines
        )
        (SeqDict.map (\_ data -> { arrows = [], eventCount = 0, rowIndex = data.rowIndex, noErrors = True }) existingTimelines)
        (Array.toIndexedList testView2.steps
            |> List.drop (range.startIndex + 1)
            |> List.take (range.endIndex - range.startIndex - 1)
            |> List.filter (\( index, _ ) -> not (isEventHidden testView2.precomputed.foldedRanges index))
            |> List.map Tuple.second
        )
        |> SeqDict.toList
        |> List.sortBy (\( _, data ) -> data.rowIndex)
        |> List.concatMap
            (\( _, data ) ->
                if data.eventCount == 0 then
                    []

                else
                    let
                        left =
                            adjustedColumIndex * timelineColumnWidth

                        top =
                            data.rowIndex * timelineRowHeight + 1 + timelineViewYOffset
                    in
                    Html.div
                        [ Html.Attributes.style "background-color"
                            (if data.noErrors then
                                "#a5afc0"

                             else
                                "#ff9c94"
                            )
                        , Html.Attributes.style "left" (px (left + 1))
                        , Html.Attributes.style "top" (px top)
                        , Html.Attributes.style "width" "14px"
                        , Html.Attributes.style "height" "14px"
                        , Html.Attributes.style "border-radius" "4px"
                        , Html.Attributes.style "pointer-events" "none"
                        , Html.Attributes.style "position" "absolute"
                        , Html.Attributes.style "color" "#12151c"
                        , Html.Attributes.style "font-weight" "700"
                        , Html.Attributes.style "font-size"
                            (if data.eventCount < 10 then
                                "13px"

                             else if data.eventCount < 100 then
                                "11px"

                             else
                                "8px"
                            )
                        , Html.Attributes.style "line-height" "14px"
                        , Html.Attributes.style "text-align" "center"
                        , Html.Attributes.style "z-index" "99"
                        ]
                        [ Html.text (String.fromInt data.eventCount)
                        ]
                        :: data.arrows
            )


{-| -}
currentStepIndex :
    Int
    -> Int
    -> SeqSet Int
    -> Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> TestViewPrecomputed
    -> Maybe Int
currentStepIndex timelineIndex stepIndex collapsedGroups steps precomputed =
    case
        previousTimelineStep
            False
            True
            (stepIndex + 1)
            (currentTimeline timelineIndex precomputed.timelines)
            steps
            collapsedGroups
            precomputed
    of
        Just ( currentIndex, _ ) ->
            Just currentIndex

        Nothing ->
            Nothing


{-| -}
getTimelines2 :
    Array (Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> Array CurrentTimeline
getTimelines2 steps =
    Array.foldl
        (\event dict ->
            SeqDict.update
                (eventTypeToTimelineType event.eventType)
                (\maybe ->
                    case maybe of
                        Just _ ->
                            maybe

                        Nothing ->
                            SeqDict.size dict |> Just
                )
                dict
        )
        SeqDict.empty
        steps
        |> SeqDict.toList
        |> List.sortBy Tuple.second
        |> List.map Tuple.first
        |> Array.fromList


visibleStepIndex : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Int
visibleStepIndex testView_ =
    if testView_.showEveryStep then
        case
            previousTimelineStep
                False
                False
                (testView_.stepIndex + 1)
                (currentTimeline testView_.timelineIndex testView_.precomputed.timelines)
                testView_.steps
                testView_.collapsedGroups
                testView_.precomputed
        of
            Just ( stepIndex2, _ ) ->
                stepIndex2

            Nothing ->
                testView_.stepIndex

    else
        -- The selected step isn't always on the selected timeline. We show what the selected timeline looked like at that point.
        testView_.stepIndex


testView : ( Int, Int ) -> List String -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> List (Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
testView windowSize groups testView_ =
    let
        stepIndex : Int
        stepIndex =
            visibleStepIndex testView_

        shownIndex : Int
        shownIndex =
            shownStepIndex testView_
    in
    case ( Array.get stepIndex testView_.steps, Array.get shownIndex testView_.steps ) of
        ( Just currentStep, Just shownStep ) ->
            let
                sizes : PanelSizes
                sizes =
                    panelSizes windowSize currentStep.testErrors testView_
            in
            viewerContainer
                [ toolbar groups shownStep testView_
                , Html.div
                    [ Html.Attributes.classList [ ( "e2e-body", True ), ( "e2e-is-narrow", sizes.isNarrow ) ] ]
                    [ if sizes.stepsWidth > 0 then
                        stepsPanel sizes.stepsWidth stepIndex testView_

                      else
                        Html.text ""
                    , Html.main_
                        [ class "e2e-main" ]
                        [ currentStepView stepIndex currentStep testView_
                        , if List.isEmpty currentStep.testErrors then
                            Html.text ""

                          else
                            Html.div
                                [ class "e2e-error"
                                , Html.Attributes.attribute "role" "alert"
                                , Html.Attributes.style "height" (px sizes.errorHeight)
                                ]
                                [ Icon.view 16 Icon.Warning
                                , Html.pre [] [ Html.text (errorsToString currentStep.testErrors) ]
                                ]
                        , clientsView sizes.stage shownStep (eventTypeToTimelineType (headline stepIndex currentStep testView_).eventType) testView_
                        ]
                    , if sizes.modelWidth > 0 then
                        modelPanel sizes.modelWidth testView_

                      else
                        Html.text ""
                    ]
                , if sizes.timelineHeight > 0 then
                    timelineView (Tuple.first windowSize) sizes.timelineHeight stepIndex testView_

                  else
                    Html.text ""
                ]

        _ ->
            []


type alias PanelSizes =
    { isNarrow : Bool, stepsWidth : Int, modelWidth : Int, timelineHeight : Int, errorHeight : Int, stage : ( Int, Int ) }


{-| The clients are scaled to fit the space that's left, so we need to know how much that is.
-}
panelSizes : ( Int, Int ) -> List TestError -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> PanelSizes
panelSizes ( windowWidth, windowHeight ) errors testView_ =
    let
        barHeight : number
        barHeight =
            44

        -- The toolbar, the current step and the error
        above : Int -> Int
        above errorHeight2 =
            barHeight * 2 + errorHeight2

        -- There the current step has a second row, so there's room for what it says
        aboveNarrow : Int -> Int
        aboveNarrow errorHeight2 =
            above errorHeight2 + 28
    in
    if windowWidth <= 760 then
        let
            errorHeight2 : Int
            errorHeight2 =
                errorHeight windowWidth errors
        in
        { isNarrow = True
        , errorHeight = errorHeight2
        , stepsWidth =
            if testView_.showSteps && not testView_.showModel then
                windowWidth

            else
                0
        , modelWidth =
            if testView_.showModel then
                windowWidth

            else
                0
        , timelineHeight = 0
        , stage =
            ( windowWidth
            , if testView_.showSteps || testView_.showModel then
                (windowHeight - aboveNarrow errorHeight2) * 11 // 20

              else
                windowHeight - aboveNarrow errorHeight2
            )
        }

    else
        let
            stepsWidth : Int
            stepsWidth =
                if testView_.showSteps then
                    clamp 240 340 (windowWidth * 24 // 100)

                else
                    0

            modelWidth : Int
            modelWidth =
                if testView_.showModel then
                    clamp 260 560 (windowWidth * 30 // 100)

                else
                    0

            timelineHeight2 : Int
            timelineHeight2 =
                if testView_.showTimeline then
                    min (timelineHeight testView_.precomputed + 11) (windowHeight * 35 // 100)

                else
                    0

            errorHeight2 : Int
            errorHeight2 =
                errorHeight (windowWidth - stepsWidth - modelWidth) errors
        in
        { isNarrow = False
        , errorHeight = errorHeight2
        , stepsWidth = stepsWidth
        , modelWidth = modelWidth
        , timelineHeight = timelineHeight2
        , stage = ( windowWidth - stepsWidth - modelWidth, windowHeight - above errorHeight2 - timelineHeight2 )
        }


{-| An estimate that's never too small for short errors. Long ones scroll.
-}
errorHeight : Int -> List TestError -> Int
errorHeight width errors =
    let
        lines : Int
        lines =
            errorsToString errors
                |> String.lines
                |> List.map (\line -> 1 + String.length line * 8 // max 1 (width - 70))
                |> List.sum
    in
    if List.isEmpty errors then
        0

    else
        clamp 1 8 lines * 18 + 24


errorsToString : List TestError -> String
errorsToString errors =
    List.map testErrorToString errors |> String.join "\n\n"


toolbar : List String -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
toolbar groups currentStep testView_ =
    Html.header
        [ class "e2e-bar" ]
        [ Html.button
            [ class "e2e-button e2e-home"
            , Html.Attributes.title "Back to all tests (escape)"
            , Html.Attributes.attribute "aria-label" "All tests"
            , Html.Events.onClick PressedBackToOverview
            ]
            [ Icon.view 16 Icon.ArrowLeft, Html.span [] [ Html.text "All tests" ] ]
        , Html.div
            [ class "e2e-path" ]
            (List.concatMap
                (\name -> [ Html.span [ class "e2e-path-group" ] [ Html.text name ], Icon.view 12 Icon.ChevronRight ])
                groups
                ++ [ Html.h1 [ Html.Attributes.title testView_.testName ] [ Html.text testView_.testName ] ]
            )
        , elapsedTimeView currentStep testView_
        , Html.div
            [ class "e2e-toggles" ]
            [ toolButton
                { icon = Icon.Steps
                , label = "Steps"
                , title = "Show the list of steps (s)"
                , isPressed = testView_.showSteps
                , class = ""
                , onPress = PressedTogglePanel StepsPanel
                }
            , toolButton
                { icon = Icon.Timeline
                , label = "Timeline"
                , title = "Show the timeline (t)"
                , isPressed = testView_.showTimeline
                , class = "e2e-toggle-timeline"
                , onPress = PressedTogglePanel TimelinePanel
                }
            , toolButton
                { icon = Icon.Braces
                , label = "Model"
                , title = "Show the model (m)"
                , isPressed = testView_.showModel
                , class = ""
                , onPress = PressedTogglePanel ModelPanel
                }
            ]
        ]


modelPanel : Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
modelPanel width testView_ =
    let
        selectedTimeline : CurrentTimeline
        selectedTimeline =
            currentTimeline testView_.timelineIndex testView_.precomputed.timelines

        withIndex : Int -> Maybe ( Int, Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
        withIndex index =
            Array.get index testView_.steps |> Maybe.map (Tuple.pair index)

        shownStep : Maybe ( Int, Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
        shownStep =
            currentStepIndex
                testView_.timelineIndex
                (shownStepIndex testView_)
                testView_.collapsedGroups
                testView_.steps
                testView_.precomputed
                |> Maybe.andThen withIndex

        otherStep : Maybe ( Int, Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel )
        otherStep =
            compareWith testView_ |> Maybe.andThen withIndex
    in
    Html.aside
        [ class "e2e-panel e2e-panel-model"
        , Html.Attributes.attribute "aria-label" "Model"
        , Html.Attributes.style "width" (px width)
        ]
        [ Html.div
            [ class "e2e-panel-top" ]
            (Array.toList testView_.precomputed.timelines
                |> List.map
                    (\timeline ->
                        Html.button
                            [ class "e2e-button"
                            , Html.Attributes.attribute "aria-pressed" (boolToString (timeline == selectedTimeline))
                            , Html.Events.onClick (PressedTimeline timeline)
                            ]
                            [ Html.text (timelineName testView_ timeline) ]
                    )
            )
        , Html.div
            [ class "e2e-panel-top" ]
            [ Html.div
                [ Html.Attributes.style "flex" "1" ]
                (case ( testView_.diffWithIndex, otherStep ) of
                    ( Just _, Just ( otherIndex, other ) ) ->
                        [ Html.text "Compared with "
                        , Html.span [ Effect.TreeView.oldColor ]
                            [ Html.text
                                (timelineName testView_ (eventTypeToTimelineType other.eventType)
                                    ++ " at step "
                                    ++ stepNumber testView_ otherIndex
                                )
                            ]
                        ]

                    ( Nothing, Just _ ) ->
                        [ Html.span [ Effect.TreeView.newColor ] [ Html.text "Changes" ], Html.text " since the step before" ]

                    _ ->
                        [ Html.text
                            (if testView_.showChanges then
                                "Nothing changed here"

                             else
                                "The whole model"
                            )
                        ]
                )
            , if testView_.diffWithIndex /= Nothing then
                Html.button [ class "e2e-button", Html.Events.onClick PressedStopComparing ] [ Html.text "Stop comparing" ]

              else
                Html.button
                    [ class "e2e-button"
                    , Html.Attributes.attribute "aria-pressed" (boolToString testView_.showChanges)
                    , Html.Attributes.title "Right click a step on the timeline to compare with that one instead"
                    , Html.Events.onClick (PressedShowChanges (not testView_.showChanges))
                    ]
                    [ Html.text "Mark changes" ]
            ]
        , case ( shownStep, otherStep ) of
            ( Just ( _, step ), Just ( _, other ) ) ->
                Html.div [ class "e2e-model" ] [ Html.Lazy.lazy3 modelDiffView testView_.collapsedFields step other ]

            ( Just ( _, step ), Nothing ) ->
                Html.div [ class "e2e-model" ] [ Html.Lazy.lazy2 modelView testView_.collapsedFields step ]

            ( Nothing, _ ) ->
                Html.div
                    [ class "e2e-empty" ]
                    [ Html.p [] [ Html.text (timelineName testView_ selectedTimeline ++ " hasn't started yet at this step.") ] ]
        ]


{-| A single client, filling the whole window. Used in the iframes of clientsView.
-}
onlyClientView :
    ClientId
    -> EndToEndTestHelper toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> List (Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
onlyClientView clientId instructions testView_ =
    case Array.get testView_.stepIndex testView_.steps of
        Just step ->
            case SeqDict.get clientId step.frontends of
                Just frontend ->
                    (getState instructions).frontendApp.view frontend.model |> .body |> List.map (Html.map (\_ -> NoOp))

                Nothing ->
                    []

        Nothing ->
            []


{-| Every client that takes part in the test, in the order they first appear.
-}
clientsInTest : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> List ClientId
clientsInTest testView_ =
    Array.toList testView_.precomputed.timelines
        |> List.filterMap
            (\timeline ->
                case timeline of
                    FrontendTimeline clientId ->
                        Just clientId

                    BackendTimeline ->
                        Nothing
            )


isShowingAllClients : TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Bool
isShowingAllClients testView_ =
    testView_.showAllClients


{-| The nearest step, on any timeline, that isn't inside a collapsed group.
-}
neighbouringStep : Int -> Int -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Maybe Int
neighbouringStep direction stepIndex testView_ =
    if stepIndex < 0 || stepIndex >= Array.length testView_.steps then
        Nothing

    else if
        isEventHidden (collapsedRanges testView_.collapsedGroups testView_.precomputed) stepIndex
            || (case Array.get stepIndex testView_.steps |> Maybe.map .eventType of
                    Just (CollapsableGroupEnd _) ->
                        True

                    _ ->
                        False
               )
    then
        neighbouringStep direction (stepIndex + direction) testView_

    else
        Just stepIndex


{-| The clients side by side, each with a window of its own that's the size the test gave it, scaled down so they all fit.
-}
clientsView : ( Int, Int ) -> Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> CurrentTimeline -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
clientsView ( width, height ) shownStep activeTimeline testView_ =
    let
        allClients : List ClientId
        allClients =
            clientsInTest testView_

        selectedTimeline : CurrentTimeline
        selectedTimeline =
            currentTimeline testView_.timelineIndex testView_.precomputed.timelines

        clients : List { clientId : ClientId, connected : Bool, url : String, width : Int, height : Int }
        clients =
            List.filter (\clientId -> testView_.showAllClients || FrontendTimeline clientId == selectedTimeline) allClients
                |> List.filterMap
                    (\clientId ->
                        let
                            toClient : Bool -> EventFrontend frontendModel -> { clientId : ClientId, connected : Bool, url : String, width : Int, height : Int }
                            toClient connected frontend =
                                { clientId = clientId
                                , connected = connected
                                , url = urlPath frontend.url
                                , width = frontend.windowSize.width
                                , height = frontend.windowSize.height
                                }
                        in
                        case SeqDict.get clientId shownStep.frontends of
                            Just frontend ->
                                Just (toClient True frontend)

                            Nothing ->
                                -- Keep its place while it isn't connected, so the others don't move around
                                Array.foldl
                                    (\step found ->
                                        case found of
                                            Just _ ->
                                                found

                                            Nothing ->
                                                SeqDict.get clientId step.frontends
                                    )
                                    Nothing
                                    testView_.steps
                                    |> Maybe.map (toClient False)
                    )

        layout : { scale : Float, positions : List { x : Float, y : Float } }
        layout =
            clientsLayout ( width, height - roomForCaptions ( width, height ) testView_.precomputed.notes ) clients
    in
    if List.isEmpty clients then
        Html.div
            [ class "e2e-stage", Html.Attributes.style "height" (px height) ]
            [ Html.div
                [ class "e2e-empty" ]
                [ Html.p
                    []
                    [ Html.text
                        (if List.isEmpty allClients then
                            "Nobody opens the app in this test."

                         else
                            "The backend doesn't have a screen, but you can look at its model."
                        )
                    ]
                , if testView_.showModel then
                    Html.text ""

                  else
                    Html.button
                        [ class "e2e-button"
                        , Html.Attributes.attribute "aria-pressed" "true"
                        , Html.Events.onClick (PressedTogglePanel ModelPanel)
                        ]
                        [ Html.text "Show the model" ]
                ]
            ]

    else
        Html.Keyed.node
            "div"
            [ Html.Attributes.classList [ ( "e2e-stage", True ), ( "e2e-is-playing", testView_.playing /= Nothing ) ]
            , Html.Attributes.style "height" (px height)
            ]
            (List.map2
                (\client { x, y } ->
                    ( String.fromInt testView_.index ++ " " ++ Effect.Lamdera.clientIdToString client.clientId
                    , clientView
                        layout.scale
                        x
                        y
                        (List.length allClients > 1)
                        (activeTimeline == FrontendTimeline client.clientId)
                        client
                        testView_
                    )
                )
                clients
                layout.positions
                ++ [ ( "note", noteView ( toFloat width, toFloat height ) layout.scale (List.map2 Tuple.pair clients layout.positions) testView_ ) ]
            )


{-| The screens don't get smaller when a caption shows up, so leave room for the longest one from the start.
-}
roomForCaptions : ( Int, Int ) -> List Note -> Int
roomForCaptions ( width, height ) notes =
    List.filter (\note -> note.at == Caption) notes
        |> List.map (\note -> ceiling (captionSize (toFloat width) note).height + 12)
        |> List.maximum
        |> Maybe.withDefault 0
        |> min (height * 2 // 5)


captionSize : Float -> Note -> { width : Float, height : Float }
captionSize stageWidth note =
    Effect.Note.size (min Effect.Note.captionWidth (stageWidth - 24)) note


{-| What the current steps are for, next to the element that it's about or underneath the screens.
-}
noteView :
    ( Float, Float )
    -> Float
    -> List ( { a | clientId : ClientId, connected : Bool, width : Int, height : Int }, { x : Float, y : Float } )
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
noteView ( stageWidth, stageHeight ) scale clients testView_ =
    let
        screens : List ( ClientId, Rect )
        screens =
            List.map
                (\( client, { x, y } ) ->
                    ( client.clientId
                    , { x = x, y = y + clientLabelHeight, width = toFloat client.width * scale, height = toFloat client.height * scale }
                    )
                )
                clients

        onStage : ClientId -> Rect -> Maybe Rect
        onStage clientId rect =
            List.filter (\( clientId2, _ ) -> clientId == clientId2) screens
                |> List.head
                |> Maybe.map
                    (\( _, screen ) ->
                        { x = screen.x + rect.x * scale
                        , y = screen.y + rect.y * scale
                        , width = rect.width * scale
                        , height = rect.height * scale
                        }
                    )

        asCaption : Note -> List (Html msg)
        asCaption note =
            let
                { width, height } =
                    captionSize stageWidth note

                below : Float
                below =
                    List.map (\( _, screen ) -> screen.y + screen.height) screens |> List.maximum |> Maybe.withDefault 0
            in
            [ bubbleView note { x = (stageWidth - width) / 2, y = min (below + 14) (stageHeight - height - 8), width = width, height = height } ]

        content : Note -> List (Html msg)
        content note =
            case note.at of
                Caption ->
                    asCaption note

                Beside clientId _ ->
                    case noteSeenNow note testView_ of
                        Just seen ->
                            case Maybe.andThen (onStage clientId) seen.first of
                                Just target ->
                                    let
                                        bubble : Rect
                                        bubble =
                                            Effect.Note.place
                                                { stage = { width = stageWidth, height = stageHeight }
                                                , bubble = Effect.Note.size (min 350 (stageWidth - 20)) note
                                                , target = target
                                                , avoid = List.filterMap (\( clientId2, rect ) -> onStage clientId2 rect) seen.avoid
                                                , screens = List.map Tuple.second screens
                                                }
                                    in
                                    [ bubbleView note bubble
                                    , Maybe.andThen (onStage clientId) seen.latest
                                        |> Maybe.andThen (Effect.Note.arrow bubble)
                                        |> Maybe.map arrowView
                                        |> Maybe.withDefault (Html.text "")
                                    ]

                                Nothing ->
                                    asCaption note

                        Nothing ->
                            if List.any (\( client, _ ) -> client.clientId == clientId && client.connected) clients then
                                -- We're about to know where it goes
                                []

                            else
                                asCaption note
    in
    Html.Keyed.node
        "div"
        [ class "e2e-notes", Html.Attributes.attribute "role" "status" ]
        (case currentNote testView_ of
            Just note ->
                [ ( String.fromInt testView_.index ++ " " ++ String.fromInt note.startIndex
                  , Html.div [] (content note)
                  )
                ]

            Nothing ->
                []
        )


bubbleView : Note -> Rect -> Html msg
bubbleView note { x, y, width, height } =
    Html.div
        [ class "e2e-note"
        , Html.Attributes.style "transform" ("translate(" ++ String.fromFloat (toFloat (round x)) ++ "px, " ++ String.fromFloat (toFloat (round y)) ++ "px)")
        , Html.Attributes.style "width" (String.fromFloat width ++ "px")
        , Html.Attributes.style "min-height" (String.fromFloat height ++ "px")
        ]
        [ Html.strong [] [ Html.text note.title ]
        , if note.why == "" then
            Html.text ""

          else
            Html.p [] [ Html.text note.why ]
        ]


{-| Slightly bent, like someone drew it.
-}
arrowView : { fromX : Float, fromY : Float, toX : Float, toY : Float } -> Html msg
arrowView { fromX, fromY, toX, toY } =
    let
        ( bendX, bendY ) =
            ( (fromX + toX) / 2 + (toY - fromY) * 0.16, (fromY + toY) / 2 - (toX - fromX) * 0.16 )

        angle : Float
        angle =
            atan2 (toY - bendY) (toX - bendX)

        point : Float -> Float -> String
        point x y =
            String.fromFloat x ++ " " ++ String.fromFloat y

        barb : Float -> String
        barb turn =
            point (toX - 13 * cos (angle + turn)) (toY - 13 * sin (angle + turn))

        path : String -> Html msg
        path className =
            Svg.path
                [ Svg.Attributes.class className
                , Svg.Attributes.d
                    ("M"
                        ++ point fromX fromY
                        ++ "Q"
                        ++ point bendX bendY
                        ++ " "
                        ++ point toX toY
                        ++ "M"
                        ++ barb 0.6
                        ++ "L"
                        ++ point toX toY
                        ++ "L"
                        ++ barb -0.6
                    )
                ]
                []
    in
    Svg.svg
        [ Svg.Attributes.class "e2e-arrow", Html.Attributes.attribute "aria-hidden" "true" ]
        [ path "e2e-arrow-edge", path "e2e-arrow-line" ]


clientView :
    Float
    -> Float
    -> Float
    -> Bool
    -> Bool
    -> { clientId : ClientId, connected : Bool, url : String, width : Int, height : Int }
    -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Html (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
clientView scale x y hasOthers isActing client testView_ =
    let
        name : String
        name =
            timelineName testView_ (FrontendTimeline client.clientId)

        width : Float
        width =
            toFloat client.width * scale

        size : String
        size =
            String.fromInt client.width ++ "×" ++ String.fromInt client.height
    in
    (if hasOthers then
        Html.button

     else
        Html.div
    )
        ([ Html.Attributes.classList
            [ ( "e2e-client", True ), ( "e2e-is-acting", isActing ), ( "e2e-is-gone", not client.connected ) ]
         , Html.Attributes.style "left" (String.fromFloat x ++ "px")
         , Html.Attributes.style "top" (String.fromFloat y ++ "px")
         , Html.Attributes.style "width" (String.fromFloat width ++ "px")
         ]
            ++ (if hasOthers then
                    if testView_.showAllClients then
                        [ Html.Events.onClick (PressedShowOneClient (FrontendTimeline client.clientId))
                        , Html.Attributes.title ("Show only " ++ name ++ " (" ++ size ++ ")")
                        ]

                    else
                        [ Html.Events.onClick PressedShowAllClients
                        , Html.Attributes.title ("Show everyone (this is " ++ size ++ ")")
                        ]

                else
                    [ Html.Attributes.title size ]
               )
        )
        [ Html.span
            [ class "e2e-client-name" ]
            [ Html.b [] [ Html.text name ]
            , Html.span
                []
                [ Html.text
                    (if client.connected then
                        client.url

                     else
                        "Not connected"
                    )
                ]
            ]
        , Html.span
            [ class "e2e-screen"
            , Html.Attributes.style "width" (String.fromFloat width ++ "px")
            , Html.Attributes.style "height" (String.fromFloat (toFloat client.height * scale) ++ "px")
            ]
            [ Html.iframe
                [ Html.Attributes.src (onlyClientToUrl { testIndex = testView_.index, clientId = client.clientId, stepIndex = testView_.framesStartedAt })
                , Html.Attributes.id (frameId client.clientId)
                , Html.Events.on "load" (Json.Decode.succeed (FrameLoaded client.clientId))
                , Html.Attributes.title (name ++ "'s screen")
                , Html.Attributes.tabindex -1
                , Html.Attributes.style "width" (px client.width)
                , Html.Attributes.style "height" (px client.height)
                , Html.Attributes.style "transform" ("scale(" ++ String.fromFloat scale ++ ")")
                , Html.Attributes.style "visibility"
                    (if client.connected then
                        "visible"

                     else
                        "hidden"
                    )
                ]
                []
            , targetView scale isActing client.clientId testView_
            , pointerView scale isActing client.clientId testView_
            ]
        ]


clientLabelHeight : number
clientLabelHeight =
    24


{-| Try every number of rows and pick the one where the clients end up largest.
-}
clientsLayout : ( Int, Int ) -> List { a | width : Int, height : Int } -> { scale : Float, positions : List { x : Float, y : Float } }
clientsLayout ( availableWidth, availableHeight ) clients =
    let
        gap : Float
        gap =
            16

        toRows : Int -> List (List { a | width : Int, height : Int })
        toRows rowCount =
            chunksOf (ceiling (toFloat (List.length clients) / toFloat rowCount)) clients

        rowWidth : List { a | width : Int, height : Int } -> Float
        rowWidth row =
            List.map .width row |> List.sum |> toFloat

        rowHeight : List { a | width : Int, height : Int } -> Float
        rowHeight row =
            List.map .height row |> List.maximum |> Maybe.withDefault 0 |> toFloat

        scaleFor : List (List { a | width : Int, height : Int }) -> Float
        scaleFor rows =
            List.map
                (\row -> (toFloat availableWidth - gap * toFloat (List.length row + 1)) / max 1 (rowWidth row))
                rows
                |> List.minimum
                |> Maybe.withDefault 1
                |> min
                    ((toFloat availableHeight - gap - toFloat (List.length rows) * (gap + clientLabelHeight))
                        / max 1 (List.sum (List.map rowHeight rows))
                    )
                |> clamp 0.05 1

        ( scale, bestRows ) =
            List.range 1 (List.length clients)
                |> List.map toRows
                |> List.foldl
                    (\rows ( bestScale, best ) ->
                        if scaleFor rows > bestScale then
                            ( scaleFor rows, rows )

                        else
                            ( bestScale, best )
                    )
                    ( 0, [] )

        placeRow : List { a | width : Int, height : Int } -> ( Float, List { x : Float, y : Float } ) -> ( Float, List { x : Float, y : Float } )
        placeRow row ( y, placed ) =
            let
                usedWidth : Float
                usedWidth =
                    rowWidth row * scale + gap * toFloat (List.length row - 1)
            in
            ( y + clientLabelHeight + rowHeight row * scale + gap
            , List.foldl
                (\client ( x, placed2 ) -> ( x + toFloat client.width * scale + gap, { x = x, y = y } :: placed2 ))
                ( (toFloat availableWidth - usedWidth) / 2, placed )
                row
                |> Tuple.second
            )
    in
    { scale = scale
    , positions = List.foldl placeRow ( gap, [] ) bestRows |> Tuple.second |> List.reverse
    }


chunksOf : Int -> List a -> List (List a)
chunksOf size list =
    if List.isEmpty list then
        []

    else
        List.take (max 1 size) list :: chunksOf size (List.drop (max 1 size) list)


elapsedTimeView : Event toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> TestView toBackend frontendMsg frontendModel toFrontend backendMsg backendModel -> Html msg
elapsedTimeView currentStep testView_ =
    case Array.get 0 testView_.steps of
        Just startEvent ->
            Html.span
                [ class "e2e-clock"
                , Html.Attributes.title ("Time since the test started, on " ++ dateToString startEvent.time ++ " UTC")
                ]
                [ Html.text (Effect.StepText.clock (Time.posixToMillis currentStep.time - Time.posixToMillis startEvent.time)) ]

        Nothing ->
            Html.text ""


dateToString : Time.Posix -> String
dateToString time =
    (case Time.toMonth Time.utc time of
        Time.Jan ->
            "Jan"

        Time.Feb ->
            "Feb"

        Time.Mar ->
            "Mar"

        Time.Apr ->
            "Apr"

        Time.May ->
            "May"

        Time.Jun ->
            "Jun"

        Time.Jul ->
            "Jul"

        Time.Aug ->
            "Aug"

        Time.Sep ->
            "Sep"

        Time.Oct ->
            "Oct"

        Time.Nov ->
            "Nov"

        Time.Dec ->
            "Dec"
    )
        ++ " "
        ++ String.fromInt (Time.toDay Time.utc time)
        ++ ", "
        ++ String.fromInt (Time.toYear Time.utc time)
        ++ " "
        ++ String.padLeft 2 '0' (String.fromInt (Time.toHour Time.utc time))
        ++ ":"
        ++ String.padLeft 2 '0' (String.fromInt (Time.toMinute Time.utc time))


{-| -}
ellipsis : Int -> String -> Html msg
ellipsis width text_ =
    Html.div
        [ Html.Attributes.style "white-space" "nowrap"
        , Html.Attributes.style "text-overflow" "ellipsis"
        , Html.Attributes.style "width" (String.fromInt width ++ "px")
        , Html.Attributes.style "overflow-x" "hidden"
        , Html.Attributes.style "padding" "4px"
        ]
        [ Html.text text_ ]


{-| -}
type alias ViewerWith a =
    { cmds : Task.Task FileLoadError a }


{-| View your end-to-end tests in a elm reactor style app.

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\image jsonData ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addBytesFile "/test.png"
            |> Effect.Test.addBytesFile "/data.json"
            |> Effect.Test.startViewer

-}
viewerWith : a -> ViewerWith a
viewerWith a =
    { cmds = Task.succeed a }


{-| View your end-to-end tests in a elm reactor style app.

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\image jsonData ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addBytesFile "/test.png"
            |> Effect.Test.addBytesFile "/data.json"
            |> Effect.Test.startViewer

-}
startViewer :
    ViewerWith (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    -> Program () (Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
startViewer viewerWith2 =
    Browser.application
        { init = init
        , update = update viewerWith2
        , view = view
        , subscriptions = viewerSubscriptions
        , onUrlRequest = UrlClicked
        , onUrlChange = UrlChanged
        }


{-| Msg type for a headless end to end test runner.
-}
type HeadlessMsg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    = HeadlessMsg (Result FileLoadError (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)))


{-| Create a headless test runner.

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\image jsonData ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addBytesFile "/test.png"
            |> Effect.Test.addBytesFile "/data.json"
            |> Effect.Test.startHeadless

-}
startHeadless :
    (Json.Encode.Value -> Cmd (HeadlessMsg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    -> ViewerWith (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    -> Program () () (HeadlessMsg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
startHeadless outputResults viewerWith2 =
    Platform.worker
        { init = \_ -> ( (), Task.attempt HeadlessMsg viewerWith2.cmds )
        , update = headlessUpdate outputResults
        , subscriptions = \_ -> Sub.none
        }


{-| -}
headlessUpdate :
    (Json.Encode.Value -> Cmd (HeadlessMsg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    -> HeadlessMsg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> ()
    -> ( (), Cmd (HeadlessMsg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) )
headlessUpdate outputResults (HeadlessMsg result) () =
    case result of
        Ok tests ->
            let
                errors : String -> List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) -> List String
                errors path tests2 =
                    List.concatMap
                        (\group2 ->
                            case group2 of
                                EndToEndTest test ->
                                    let
                                        state : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                                        state =
                                            instructionsToState test
                                    in
                                    case state.testErrors of
                                        [] ->
                                            []

                                        firstError :: _ ->
                                            [ " - " ++ path ++ state.testName ++ ": " ++ firstErrorToString firstError state ]

                                EndToEndTestGroup name endToEndTests ->
                                    errors (path ++ name ++ "/") endToEndTests
                        )
                        tests2

                errors2 : List String
                errors2 =
                    errors "" tests
            in
            if List.isEmpty errors2 then
                ( (), outputResults Json.Encode.null )

            else
                ( (), "The following tests failed:\n" ++ String.join "\n" errors2 |> Json.Encode.string |> outputResults )

        Err error ->
            ( ()
            , "Test setup failed: " ++ fileLoadErrorToString error |> Json.Encode.string |> outputResults
            )


{-| Loads necessary files and returns a list of tests to run. Useful if you want to create your own test runner.
-}
getTestResults :
    ViewerWith (List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel))
    -> Task.Task FileLoadError (List ( String, () -> Result String () ))
getTestResults viewerWith2 =
    Task.map (getTestResultsHelper "") viewerWith2.cmds


getTestResultsHelper :
    String
    -> List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> List ( String, () -> Result String () )
getTestResultsHelper path tests2 =
    List.concatMap
        (\group2 ->
            case group2 of
                EndToEndTest test ->
                    [ ( path ++ getTestName test
                      , \() ->
                            let
                                state : State toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
                                state =
                                    instructionsToState test
                            in
                            case state.testErrors of
                                [] ->
                                    Ok ()

                                firstError :: _ ->
                                    firstErrorToString firstError state |> Err
                      )
                    ]

                EndToEndTestGroup name endToEndTests ->
                    getTestResultsHelper (path ++ name ++ "/") endToEndTests
        )
        tests2


{-| -}
viewerSubscriptions :
    Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel
    -> Sub (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
viewerSubscriptions _ =
    Sub.batch
        [ Browser.Events.onKeyDown (Json.Decode.oneOf [ decodeArrows, decodeShortcuts, decodeSpace ])
        , Browser.Events.onResize GotWindowSize
        ]


{-| -}
decodeArrows : Json.Decode.Decoder (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
decodeArrows =
    Json.Decode.map2
        Tuple.pair
        (Json.Decode.field "key" Json.Decode.string)
        (Json.Decode.field "shiftKey" Json.Decode.bool)
        |> Json.Decode.andThen
            (\( key, isShiftHeld ) ->
                if key == "ArrowLeft" then
                    PressedArrowKey ArrowLeft |> Json.Decode.succeed

                else if key == "ArrowRight" then
                    PressedArrowKey ArrowRight |> Json.Decode.succeed

                else if key == "ArrowUp" && not isShiftHeld then
                    PressedMainStep -1 |> Json.Decode.succeed

                else if key == "ArrowDown" && not isShiftHeld then
                    PressedMainStep 1 |> Json.Decode.succeed

                else if key == "ArrowUp" then
                    PressedArrowKey ArrowUp |> Json.Decode.succeed

                else if key == "ArrowDown" then
                    PressedArrowKey ArrowDown |> Json.Decode.succeed

                else
                    Json.Decode.fail ""
            )


decodeShortcuts : Json.Decode.Decoder (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
decodeShortcuts =
    Json.Decode.map4
        (\key ctrl meta alt ->
            if ctrl || meta || alt then
                Json.Decode.fail ""

            else if key == "Escape" then
                Json.Decode.succeed PressedEscape

            else if List.member key [ "s", "t", "m", "e", "b", "p" ] then
                Json.Decode.succeed (PressedShortcut key)

            else
                Json.Decode.fail ""
        )
        (Json.Decode.field "key" Json.Decode.string)
        (Json.Decode.field "ctrlKey" Json.Decode.bool)
        (Json.Decode.field "metaKey" Json.Decode.bool)
        (Json.Decode.field "altKey" Json.Decode.bool)
        |> Json.Decode.andThen identity


{-| The space bar plays and pauses, unless it's pressing the button that has the focus. In the step list it always does, so you can click a step and play from there.
-}
decodeSpace : Json.Decode.Decoder (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
decodeSpace =
    Json.Decode.map3
        (\key tag id -> key == " " && (not (List.member tag [ "BUTTON", "INPUT" ]) || String.startsWith (stepRowId 0 |> String.dropRight 1) id))
        (Json.Decode.field "key" Json.Decode.string)
        (Json.Decode.at [ "target", "tagName" ] Json.Decode.string)
        (Json.Decode.at [ "target", "id" ] Json.Decode.string)
        |> Json.Decode.andThen
            (\isPlay ->
                if isPlay then
                    Json.Decode.succeed (PressedShortcut " ")

                else
                    Json.Decode.fail ""
            )


{-| -}
type ArrowKey
    = ArrowLeft
    | ArrowRight
    | ArrowUp
    | ArrowDown


{-| View your end-to-end tests in a elm reactor style app.

        main =
            viewer [{- End to end tests go here -}]

-}
viewer :
    List (EndToEndTest toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
    -> Program () (Model toBackend frontendMsg frontendModel toFrontend backendMsg backendModel) (Msg toBackend frontendMsg frontendModel toFrontend backendMsg backendModel)
viewer tests =
    Browser.application
        { init = init
        , update = update { cmds = Task.succeed tests }
        , view = view
        , subscriptions = viewerSubscriptions
        , onUrlRequest = UrlClicked
        , onUrlChange = UrlChanged
        }


{-| Add multiple files containing binary data to your tests.

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\dict ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addBytesFiles [ "/test.png", "/data.json" ]
            |> Effect.Test.startViewer

-}
addBytesFiles : List String -> ViewerWith (RegularDict.Dict String Bytes -> b) -> ViewerWith b
addBytesFiles files model =
    { cmds =
        Task.andThen
            (\tests ->
                List.map
                    (\file ->
                        Http.task
                            { method = "GET"
                            , headers = []
                            , body = Http.emptyBody
                            , url = file
                            , resolver =
                                Http.bytesResolver
                                    (\response ->
                                        case response of
                                            Http.BadUrl_ string ->
                                                Err { name = file, error = Http.BadUrl string |> HttpError }

                                            Http.Timeout_ ->
                                                Err { name = file, error = Http.Timeout |> HttpError }

                                            Http.NetworkError_ ->
                                                Err { name = file, error = Http.NetworkError |> HttpError }

                                            Http.BadStatus_ metadata _ ->
                                                Err { name = file, error = Http.BadStatus metadata.statusCode |> HttpError }

                                            Http.GoodStatus_ _ body ->
                                                Ok ( file, body )
                                    )
                            , timeout = Just 30000
                            }
                    )
                    files
                    |> Task.sequence
                    |> Task.map (\loaded -> tests (RegularDict.fromList loaded))
            )
            model.cmds
    }


{-| Add multiple files containing text data to your tests.

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\dict ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addStringFiles [ "/test.txt", "/data.json" ]
            |> Effect.Test.startViewer

-}
addStringFiles : List String -> ViewerWith (RegularDict.Dict String String -> b) -> ViewerWith b
addStringFiles files model =
    { cmds =
        Task.andThen
            (\tests ->
                List.map
                    (\file ->
                        Http.task
                            { method = "GET"
                            , headers = []
                            , body = Http.emptyBody
                            , url = file
                            , resolver =
                                Http.stringResolver
                                    (\response ->
                                        case response of
                                            Http.BadUrl_ string ->
                                                Err { name = file, error = Http.BadUrl string |> HttpError }

                                            Http.Timeout_ ->
                                                Err { name = file, error = Http.Timeout |> HttpError }

                                            Http.NetworkError_ ->
                                                Err { name = file, error = Http.NetworkError |> HttpError }

                                            Http.BadStatus_ metadata _ ->
                                                Err { name = file, error = Http.BadStatus metadata.statusCode |> HttpError }

                                            Http.GoodStatus_ _ body ->
                                                Ok ( file, body )
                                    )
                            , timeout = Just 30000
                            }
                    )
                    files
                    |> Task.sequence
                    |> Task.map (\loaded -> tests (RegularDict.fromList loaded))
            )
            model.cmds
    }


{-| Add a file containing binary data to your tests.

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\image jsonData ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addBytesFile "/test.png"
            |> Effect.Test.addBytesFile "/data.json"
            |> Effect.Test.startViewer

-}
addBytesFile : String -> ViewerWith (Bytes -> b) -> ViewerWith b
addBytesFile file model =
    { cmds =
        Task.andThen
            (\tests ->
                Http.task
                    { method = "GET"
                    , headers = []
                    , body = Http.emptyBody
                    , url = file
                    , resolver =
                        Http.bytesResolver
                            (\response ->
                                case response of
                                    Http.BadUrl_ string ->
                                        Err { name = file, error = Http.BadUrl string |> HttpError }

                                    Http.Timeout_ ->
                                        Err { name = file, error = Http.Timeout |> HttpError }

                                    Http.NetworkError_ ->
                                        Err { name = file, error = Http.NetworkError |> HttpError }

                                    Http.BadStatus_ metadata _ ->
                                        Err { name = file, error = Http.BadStatus metadata.statusCode |> HttpError }

                                    Http.GoodStatus_ _ body ->
                                        Ok (tests body)
                            )
                    , timeout = Just 30000
                    }
            )
            model.cmds
    }


{-| Add a file containing text data to your tests.

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\text jsonData ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addStringFile "/test.txt"
            |> Effect.Test.addStringFile "/data.json"
            |> Effect.Test.startViewer

-}
addStringFile : String -> ViewerWith (String -> b) -> ViewerWith b
addStringFile file model =
    { cmds =
        Task.andThen
            (\tests ->
                Http.task
                    { method = "GET"
                    , headers = []
                    , body = Http.emptyBody
                    , url = file
                    , resolver =
                        Http.stringResolver
                            (\response ->
                                case response of
                                    Http.BadUrl_ string ->
                                        Err { name = file, error = Http.BadUrl string |> HttpError }

                                    Http.Timeout_ ->
                                        Err { name = file, error = Http.Timeout |> HttpError }

                                    Http.NetworkError_ ->
                                        Err { name = file, error = Http.NetworkError |> HttpError }

                                    Http.BadStatus_ metadata _ ->
                                        Err { name = file, error = Http.BadStatus metadata.statusCode |> HttpError }

                                    Http.GoodStatus_ _ body ->
                                        Ok (tests body)
                            )
                    , timeout = Just 30000
                    }
            )
            model.cmds
    }


{-| Add a file containing data for a `Effect.WebGL.Texture.Texture` to your tests. Right now this is performed with HTTP get requests which means you can only access files in /public (or make get requests to other websites but this isn't recommended)

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\texture ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addTextureFile "/texture.png"
            |> Effect.Test.startViewer

-}
addTexture : String -> ViewerWith (Effect.WebGL.Texture.Texture -> b) -> ViewerWith b
addTexture file model =
    { cmds =
        Task.andThen
            (\tests ->
                WebGLFix.Texture.load file
                    |> Task.mapError (\error -> { name = file, error = TextureError error })
                    |> Task.map tests
            )
            model.cmds
    }


textureOptionsConvertWrap : Effect.Internal.Wrap -> WebGLFix.Texture.Wrap
textureOptionsConvertWrap wrap =
    case wrap of
        Effect.Internal.Repeat ->
            WebGLFix.Texture.repeat

        Effect.Internal.ClampToEdge ->
            WebGLFix.Texture.clampToEdge

        Effect.Internal.MirroredRepeat ->
            WebGLFix.Texture.mirroredRepeat


textureOptions : Effect.WebGL.Texture.Options -> String -> Task.Task WebGLFix.Texture.Error WebGLFix.Texture.Texture
textureOptions options file =
    WebGLFix.Texture.loadWith
        { magnify =
            case options.magnify of
                Effect.Internal.Linear ->
                    WebGLFix.Texture.linear

                _ ->
                    WebGLFix.Texture.nearest
        , minify =
            case options.minify of
                Effect.Internal.Linear ->
                    WebGLFix.Texture.linear

                Effect.Internal.Nearest ->
                    WebGLFix.Texture.nearest

                Effect.Internal.NearestMipmapNearest ->
                    WebGLFix.Texture.nearestMipmapNearest

                Effect.Internal.LinearMipmapNearest ->
                    WebGLFix.Texture.linearMipmapNearest

                Effect.Internal.NearestMipmapLinear ->
                    WebGLFix.Texture.nearestMipmapLinear

                Effect.Internal.LinearMipmapLinear ->
                    WebGLFix.Texture.linearMipmapLinear
        , horizontalWrap = textureOptionsConvertWrap options.horizontalWrap
        , verticalWrap = textureOptionsConvertWrap options.verticalWrap
        , flipY = options.flipY
        , premultiplyAlpha = options.premultiplyAlpha
        }
        file


{-| Add a file containing data for a `Effect.WebGL.Texture.Texture` to your tests. Right now this is performed with HTTP get requests which means you can only access files in /public (or make get requests to other websites but this isn't recommended)

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\texture ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addTextureFileWithOptions
                -- WebGL texture options go here
                "/texture.png"
            |> Effect.Test.startViewer

-}
addTextureWithOptions : Effect.WebGL.Texture.Options -> String -> ViewerWith (Effect.WebGL.Texture.Texture -> b) -> ViewerWith b
addTextureWithOptions options file model =
    { cmds =
        Task.andThen
            (\tests ->
                textureOptions options file
                    |> Task.mapError (\error -> { name = file, error = TextureError error })
                    |> Task.map tests
            )
            model.cmds
    }


{-| Add a file containing data for a `Effect.WebGL.Texture.Texture` to your tests. Right now this is performed with HTTP get requests which means you can only access files in /public (or make get requests to other websites but this isn't recommended)

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\dict ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addTextures [ "/cat.png", "/dog.jpg" ]
            |> Effect.Test.startViewer

-}
addTextures : List String -> ViewerWith (RegularDict.Dict String Effect.WebGL.Texture.Texture -> b) -> ViewerWith b
addTextures files model =
    { cmds =
        Task.andThen
            (\tests ->
                List.map
                    (\file ->
                        WebGLFix.Texture.load file
                            |> Task.mapError (\error -> { name = file, error = TextureError error })
                            |> Task.map (Tuple.pair file)
                    )
                    files
                    |> Task.sequence
                    |> Task.map (\loaded -> tests (RegularDict.fromList loaded))
            )
            model.cmds
    }


{-| Add a file containing data for a `Effect.WebGL.Texture.Texture` to your tests. Right now this is performed with HTTP get requests which means you can only access files in /public (or make get requests to other websites but this isn't recommended)

    import Effect.Test

    main =
        Effect.Test.viewerWith
            (\dict ->
                [{- End to end tests go here -}]
            )
            |> Effect.Test.addTexturesWithOptions Effect.WebGL.Texture.defaultOptions [ "/cat.png", "/dog.jpg" ]
            |> Effect.Test.startViewer

-}
addTexturesWithOptions : Effect.WebGL.Texture.Options -> List String -> ViewerWith (RegularDict.Dict String Effect.WebGL.Texture.Texture -> b) -> ViewerWith b
addTexturesWithOptions options files model =
    { cmds =
        Task.andThen
            (\tests ->
                List.map
                    (\file ->
                        textureOptions options file
                            |> Task.mapError (\error -> { name = file, error = TextureError error })
                            |> Task.map (Tuple.pair file)
                    )
                    files
                    |> Task.sequence
                    |> Task.map (\loaded -> tests (RegularDict.fromList loaded))
            )
            model.cmds
    }
