module TimelineTests exposing (suite)

{-| What `toTimeline` says about a finished end to end test.
-}

import Backend
import Effect.Browser.Dom as Dom
import Effect.Lamdera
import Effect.Test exposing (FileUpload(..), HttpResponse(..), MultipleFilesUpload(..))
import Effect.Time
import Expect
import Frontend
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Types exposing (BackendModel, BackendMsg, FrontendModel, FrontendMsg, ToBackend, ToFrontend)
import Url


config : Effect.Test.Config ToBackend FrontendMsg FrontendModel ToFrontend BackendMsg BackendModel
config =
    { frontendApp = Frontend.app_
    , backendApp = Backend.app_
    , handleHttpRequest = always NetworkErrorResponse
    , handlePortToJs = always Nothing
    , handleFileUpload = always UnhandledFileUpload
    , handleMultipleFilesUpload = always UnhandledMultiFileUpload
    , domain =
        { protocol = Url.Https
        , host = "chat-app.lamdera.app"
        , port_ = Nothing
        , path = ""
        , query = Nothing
        , fragment = Nothing
        }
    }


steps : List (Effect.Test.TimelineStep FrontendModel BackendModel)
steps =
    Effect.Test.start
        "Clients stay in sync"
        (Effect.Time.millisToPosix 0)
        config
        [ connect "sessionId0"
            (\client1 ->
                [ connect "sessionId1"
                    (\client2 ->
                        [ Effect.Test.collapsableGroup "Counting"
                            [ client1.click 100 (Dom.id "plusOne")
                            , client1.click 100 (Dom.id "plusOne")
                            , client1.checkView 100 (Query.has [ Selector.exactText "2" ])
                            , client2.checkView 100 (Query.has [ Selector.exactText "2" ])
                            ]
                        , client2.checkView 5000 (Query.has [ Selector.exactText "3" ])
                        ]
                    )
                ]
            )
        ]
        |> Effect.Test.toTimeline
        |> List.concatMap .steps


connect sessionId =
    Effect.Test.connectFrontend
        100
        (Effect.Lamdera.sessionIdFromString sessionId)
        "/"
        { width = 800, height = 600 }


suite : Test
suite =
    describe "toTimeline"
        [ test "the main steps are what the test did, without the messages that follow from it" <|
            \_ ->
                List.filter .isMain steps
                    |> List.map .label
                    |> Expect.equal
                        [ "BackendInit"
                        , "FrontendInitEvent: clientId 0"
                        , "FrontendInitEvent: clientId 1"
                        , "Collapsable group start: Counting"
                        , "Click \"plusOne\" button"
                        , "Click \"plusOne\" button"
                        , "Check frontend view: has exact text \"2\""
                        , "Collapsable group end: Counting"
                        , "Check frontend view: has exact text \"3\""
                        ]
        , test "the other steps are still there" <|
            \_ ->
                List.any (\step -> String.startsWith "UpdateFromBackend" step.label && not step.isMain) steps
                    |> Expect.equal True
        , test "every step has every connected client, and the groups it's in" <|
            \_ ->
                List.filter (\step -> step.label == "Click \"plusOne\" button") steps
                    |> List.map (\step -> ( List.length step.frontends, step.groups ))
                    |> Expect.equal [ ( 2, [ "Counting" ] ), ( 2, [ "Counting" ] ) ]
        , test "a failed check is on the step where it failed" <|
            \_ ->
                List.filter (\step -> step.errors /= []) steps
                    |> List.map (\step -> ( step.label, step.isMain ))
                    |> Expect.equal [ ( "Check frontend view: has exact text \"3\"", True ) ]
        ]
