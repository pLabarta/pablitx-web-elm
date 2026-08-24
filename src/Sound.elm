port module Sound exposing (Sound, click, play)


{-| The shape of a synthesized sound: JavaScript owns the actual Web Audio
API calls (Elm has no binding to them), but these numbers -- the actual
sound design -- are defined here and passed through the port, so JS is just
a dumb executor.
-}
type alias Sound =
    { duration : Float
    , attack : Float
    , decayStart : Float
    , volume : Float
    }


{-| A white-noise burst that ramps up over `attack` seconds, holds, then
fades out from `decayStart` to `duration` -- used for the nav bar's scroll
click.
-}
click : Sound
click =
    { duration = 0.3
    , attack = 0.03
    , decayStart = 0.06
    , volume = 0.8
    }


port play : Sound -> Cmd msg
