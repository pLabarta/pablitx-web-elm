module Main exposing (main)

import Browser
import Browser.Events
import Browser.Navigation
import Html exposing (Html, button, div, text)
import Html.Attributes exposing (class)
import Html.Events exposing (onClick)
import Json.Decode as Decode
import RadialMenu
import Sound
import Spin
import Svg
import Svg.Attributes as SvgAttr
import TriangleGraphic


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }


{-| Initial window width (px), passed in from JS so we know whether to lay
out the nav for mobile before the first frame renders.
-}
type alias Flags =
    { width : Int }


{-| Matches the `max-width: 700px` breakpoint used throughout styles.css.
-}
mobileBreakpoint : Int
mobileBreakpoint =
    700


type alias Model =
    { angle : Float
    , menuRotation : Float
    , muted : Bool
    , isMobile : Bool
    , touchStartX : Maybe Float
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        ( angle, spinCmd ) =
            Spin.init

        isMobile =
            flags.width <= mobileBreakpoint
    in
    ( { angle = angle
      , menuRotation = initialMenuRotation isMobile
      , muted = True
      , isMobile = isMobile
      , touchStartX = Nothing
      }
    , Cmd.map SpinMsg spinCmd
    )


{-| A touch swipe shorter than this (px) is ignored -- otherwise a plain tap
would register as a scroll step.
-}
swipeThreshold : Float
swipeThreshold =
    20


{-| "About" is the last item in `menuItems`, sitting at the last fixed angle
slot. Offset the starting rotation so it lands on the active reference angle
(due right on desktop, below the circle on mobile) -- making it the active
item on page load.
-}
initialMenuRotation : Bool -> Float
initialMenuRotation isMobile =
    let
        baseAngle =
            toFloat (List.length menuItems - 1) * RadialMenu.stepAngleFor isMobile (List.length menuItems)
    in
    RadialMenu.activeReferenceAngleFor isMobile - baseAngle


type Msg
    = SpinMsg Spin.Msg
    | SelectMenuItem String
    | Scrolled Float
    | ToggleMuted
    | WindowResized Int Int
    | TouchStarted Float
    | TouchEnded Float


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        SpinMsg spinMsg ->
            let
                ( angle, spinCmd ) =
                    Spin.update spinMsg model.angle
            in
            ( { model | angle = angle }, Cmd.map SpinMsg spinCmd )

        SelectMenuItem "cv" ->
            ( model, Browser.Navigation.load "cv.html" )

        SelectMenuItem "about" ->
            ( model, Browser.Navigation.load "about.html" )

        SelectMenuItem "works" ->
            ( model, Browser.Navigation.load "works.html" )

        SelectMenuItem "contact" ->
            ( model, Browser.Navigation.load "contact.html" )

        SelectMenuItem _ ->
            ( model, Cmd.none )

        Scrolled deltaY ->
            applyMenuStep deltaY model

        ToggleMuted ->
            ( { model | muted = not model.muted }, Cmd.none )

        WindowResized width _ ->
            ( { model | isMobile = width <= mobileBreakpoint }, Cmd.none )

        TouchStarted x ->
            ( { model | touchStartX = Just x }, Cmd.none )

        TouchEnded endX ->
            case model.touchStartX of
                Nothing ->
                    ( model, Cmd.none )

                Just startX ->
                    let
                        {- A swipe left (finger moves left, endX < startX)
                           should feel the same as scrolling down (positive
                           deltaY), matching the wheel convention used by
                           `Scrolled`.
                        -}
                        delta =
                            startX - endX

                        deltaY =
                            if abs delta < swipeThreshold then
                                0

                            else
                                delta
                    in
                    applyMenuStep deltaY { model | touchStartX = Nothing }


{-| Rotate the nav by one step in the direction `deltaY` indicates (positive
= forward/down, negative = backward/up, 0 = no-op), playing the click sound
unless muted. Shared by wheel scrolling and touch swipes.
-}
applyMenuStep : Float -> Model -> ( Model, Cmd Msg )
applyMenuStep deltaY model =
    let
        menuStepAngle =
            RadialMenu.stepAngleFor model.isMobile (List.length menuItems)

        step =
            if deltaY > 0 then
                menuStepAngle

            else if deltaY < 0 then
                -menuStepAngle

            else
                0

        playSoundCmd =
            if step == 0 || model.muted then
                Cmd.none

            else
                Sound.play Sound.click
    in
    ( { model | menuRotation = model.menuRotation + step }, playSoundCmd )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Sub.map SpinMsg Spin.subscriptions
        , Browser.Events.onResize WindowResized
        ]


menuItems : List ( String, Msg )
menuItems =
    [ ( "Contact", SelectMenuItem "contact" )
    , ( "CV", SelectMenuItem "cv" )
    , ( "Works", SelectMenuItem "works" )
    , ( "About", SelectMenuItem "about" )
    ]


wheelDeltaDecoder : Decode.Decoder Msg
wheelDeltaDecoder =
    Decode.map Scrolled (Decode.field "deltaY" Decode.float)


touchClientXDecoder : String -> (Float -> Msg) -> Decode.Decoder Msg
touchClientXDecoder touchListField toMsg =
    Decode.map toMsg
        (Decode.field touchListField (Decode.index 0 (Decode.field "clientX" Decode.float)))


touchStartDecoder : Decode.Decoder Msg
touchStartDecoder =
    touchClientXDecoder "touches" TouchStarted


touchEndDecoder : Decode.Decoder Msg
touchEndDecoder =
    touchClientXDecoder "changedTouches" TouchEnded


view : Model -> Html Msg
view model =
    div
        [ class "app"
        , Html.Events.on "wheel" wheelDeltaDecoder
        , Html.Events.on "touchstart" touchStartDecoder
        , Html.Events.on "touchend" touchEndDecoder
        ]
        [ TriangleGraphic.view TriangleGraphic.Filled model.angle
        , div [ class "title" ] [ text "pablitx" ]
        , RadialMenu.view model.isMobile model.menuRotation menuItems
        , muteButton model.muted
        ]


muteButton : Bool -> Html Msg
muteButton muted =
    button [ class "mute-button", onClick ToggleMuted ]
        [ speakerIcon muted ]


speakerIcon : Bool -> Html Msg
speakerIcon muted =
    Svg.svg
        [ SvgAttr.viewBox "0 0 24 24"
        , SvgAttr.width "43"
        , SvgAttr.height "43"
        ]
        (Svg.path
            [ SvgAttr.d "M3 9v6h4l5 5V4L7 9H3z"
            , SvgAttr.fill "#a0a0a0"
            ]
            []
            :: (if muted then
                    [ Svg.line
                        [ SvgAttr.x1 "15"
                        , SvgAttr.y1 "9"
                        , SvgAttr.x2 "22"
                        , SvgAttr.y2 "16"
                        , SvgAttr.stroke "#a0a0a0"
                        , SvgAttr.strokeWidth "2"
                        ]
                        []
                    , Svg.line
                        [ SvgAttr.x1 "22"
                        , SvgAttr.y1 "9"
                        , SvgAttr.x2 "15"
                        , SvgAttr.y2 "16"
                        , SvgAttr.stroke "#a0a0a0"
                        , SvgAttr.strokeWidth "2"
                        ]
                        []
                    ]

                else
                    [ soundWaveArc "M15.5 8.5a5 5 0 0 1 0 7"
                    , soundWaveArc "M19 5a10 10 0 0 1 0 14"
                    ]
               )
        )


soundWaveArc : String -> Html Msg
soundWaveArc d =
    Svg.path
        [ SvgAttr.d d
        , SvgAttr.fill "none"
        , SvgAttr.stroke "#a0a0a0"
        , SvgAttr.strokeWidth "2"
        , SvgAttr.strokeLinecap "round"
        ]
        []
