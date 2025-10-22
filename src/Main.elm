module Main exposing (..)

import Browser
import Browser.Navigation as Nav
import Html exposing (..)
import Html.Attributes exposing (attribute, class)
import Html.Events exposing (..)
import Html.Keyed as Keyed
import Html.Lazy exposing (lazy)
import Http
import Json.Decode exposing (Decoder, field, int, list, map2, map4, string)
import RemoteData exposing (WebData)
import Url exposing (Url)
import Url.Parser as P exposing ((</>), (<?>), Parser, top)
import Url.Parser.Query as Q



-- MAIN


main =
    Browser.application
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        , onUrlRequest = UrlRequest
        , onUrlChange = UrlChange
        }



-- MODEL


type alias Model =
    { history : List (Maybe Route)
    , key : Nav.Key
    , page : Maybe Route
    , oocData : WebData OOCData
    }


type alias OOCMessage =
    { id : Int
    , text : String
    , date : String
    , addedBy : String
    }


type alias OOCData =
    { currentId : Int
    , messages : List OOCMessage
    }


oocMessageDecoder : Decoder OOCMessage
oocMessageDecoder =
    map4 OOCMessage
        (field "id" int)
        (field "text" string)
        (field "date" string)
        (field "addedBy" string)


oocDataDecoder : Decoder OOCData
oocDataDecoder =
    map2 OOCData
        (field "currentId" int)
        (field "messages" (list oocMessageDecoder))


init : () -> Url -> Nav.Key -> ( Model, Cmd Msg )
init _ url key =
    let
        route =
            P.parse routeParser url

        cmd =
            case route of
                Just (Viewing (Just str)) ->
                    getOOCMessages str

                _ ->
                    Cmd.none
    in
    ( Model [ route ] key route RemoteData.NotAsked
    , cmd
    )


type Route
    = Home
    | Viewing (Maybe String)


routeParser : Parser (Route -> a) a
routeParser =
    P.oneOf
        [ P.map Home top
        , P.map Viewing (P.s "view" <?> Q.string "q")
        ]



-- UPDATE


type Msg
    = UrlChange Url
    | UrlRequest Browser.UrlRequest
    | DataResponse (WebData OOCData)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        UrlChange url ->
            let
                route =
                    P.parse routeParser url

                cmd =
                    case route of
                        Just (Viewing (Just str)) ->
                            getOOCMessages str

                        _ ->
                            Cmd.none
            in
            ( { model | history = route :: model.history }
            , cmd
            )

        UrlRequest request ->
            case request of
                Browser.Internal url ->
                    ( model
                    , Nav.pushUrl model.key (Url.toString url)
                    )

                Browser.External url ->
                    ( model
                    , Nav.load url
                    )

        DataResponse data ->
            ( { model | oocData = data }
            , Cmd.none
            )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.none



-- VIEW


view model =
    case model.page of
        Nothing ->
            Browser.Document (renderTitle (Just "Error"))
                [ text "Couldn't find this page" ]

        Just page ->
            case page of
                Home ->
                    Browser.Document (renderTitle Nothing)
                        [ text "This is the home page." ]

                Viewing url ->
                    case url of
                        Nothing ->
                            Browser.Document (renderTitle (Just "Error"))
                                [ text "Please provide a q query param" ]

                        Just urlStr ->
                            case model.oocData of
                                RemoteData.NotAsked ->
                                    Browser.Document (renderTitle (Just "Initialising"))
                                        [ text "Initialising..." ]

                                RemoteData.Loading ->
                                    Browser.Document (renderTitle (Just "Loading"))
                                        [ text "Loading.." ]

                                RemoteData.Failure err ->
                                    Browser.Document (renderTitle (Just "Error"))
                                        [ text ("Error: " ++ Debug.toString err) ]

                                RemoteData.Success data ->
                                    Browser.Document (renderTitle Nothing)
                                        [ viewOOCData data ]


renderTitle : Maybe String -> String
renderTitle title =
    case title of
        Nothing ->
            "OOC Viewer"

        Just s ->
            s ++ " - OOC Viewer"


viewDateStr : String -> Html msg
viewDateStr dateStr =
    Html.node "intl-date"
        [ attribute "date" dateStr ]
        []


viewOOCMessage : OOCMessage -> Html msg
viewOOCMessage msg =
    li []
        [ div [] [ text ("#" ++ String.fromInt msg.id) ]
        , viewDateStr msg.date
        , div [] [ text msg.text ]
        ]


viewKeyedOOCMessage : OOCMessage -> ( String, Html msg )
viewKeyedOOCMessage msg =
    ( String.fromInt msg.id, lazy viewOOCMessage msg )


viewOOCData : OOCData -> Html msg
viewOOCData data =
    section [ class "messages" ]
        [ h1 [] [ text ("Current ID: " ++ String.fromInt data.currentId) ]
        , Keyed.node "ul" [] (List.map viewKeyedOOCMessage data.messages)
        ]



-- HTTP


getOOCMessages : String -> Cmd Msg
getOOCMessages url =
    Http.get
        { url = url
        , expect = Http.expectJson (RemoteData.fromResult >> DataResponse) oocDataDecoder
        }



-- getRandomQuote : Cmd Msg
-- getRandomQuote =
--   Http.get
--     { url = "https://elm-lang.org/api/random-quotes"
--     , expect = Http.expectJson GotQuote quoteDecoder
--     }
-- quoteDecoder : Decoder Quote
-- quoteDecoder =
--   map4 Quote
--     (field "quote" string)
--     (field "source" string)
--     (field "author" string)
--     (field "year" int)
