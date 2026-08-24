module AboutTriangle exposing (main)

{-| A standalone program that reuses `TriangleGraphic` (the same rotating
triangle/circle graphic from the homepage) and `Spin` (the same rotation
behavior) for embedding on plain static pages like about.html, sized
smaller and sitting in normal document flow rather than fullscreen.
-}

import Browser
import Spin
import TriangleGraphic


main : Program () Float Spin.Msg
main =
    Browser.element
        { init = \_ -> Spin.init
        , update = Spin.update
        , view = TriangleGraphic.view TriangleGraphic.OutlineOnly
        , subscriptions = \_ -> Spin.subscriptions
        }
