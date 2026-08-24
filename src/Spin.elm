module Spin exposing (Msg, init, subscriptions, update)

{-| Shared "rotate this angle over time, starting from a random position"
behavior used by both the homepage triangle (`Main`) and the standalone one
embedded on static pages (`AboutTriangle`).
-}

import Browser.Events
import Random


type Msg
    = Tick Float
    | SetStartingAngle Float


rotationSpeed : Float
rotationSpeed =
    0.00375


{-| Starting angle (0) plus the command to randomize it once the program
starts.
-}
init : ( Float, Cmd Msg )
init =
    ( 0, Random.generate SetStartingAngle (Random.float 0 360) )


update : Msg -> Float -> ( Float, Cmd Msg )
update msg angle =
    case msg of
        Tick delta ->
            ( modByFloat 360 (angle + delta * rotationSpeed), Cmd.none )

        SetStartingAngle startingAngle ->
            ( startingAngle, Cmd.none )


subscriptions : Sub Msg
subscriptions =
    Browser.Events.onAnimationFrameDelta Tick


modByFloat : Float -> Float -> Float
modByFloat divisor value =
    value - divisor * toFloat (floor (value / divisor))
