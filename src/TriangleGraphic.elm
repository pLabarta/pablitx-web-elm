module TriangleGraphic exposing (Style(..), view)

import Svg exposing (Svg, circle, polygon, svg)
import Svg.Attributes as SvgAttr


strokeColor : String
strokeColor =
    "#a0a0a0"


strokeWidthFor : Style -> String
strokeWidthFor style =
    case style of
        Filled ->
            "2"

        OutlineOnly ->
            "4"


backgroundColor : String
backgroundColor =
    "#1c1c1c"


circleFillColor : String
circleFillColor =
    "#585858"


tipDotRadius : String
tipDotRadius =
    "8"


touchRingRadius : Float
touchRingRadius =
    16


{-| Center of the whole graphic, in SVG user units.
-}
center : ( Float, Float )
center =
    ( 250, 250 )


{-| Radius of the small (inner) equilateral triangle's circumscribed circle.
The circle and its tip dots sit exactly on this radius, so they always touch.
-}
innerRadius : Float
innerRadius =
    204


{-| The outer triangle is the anti-medial triangle of the inner one: for an
equilateral triangle that means twice the radius, pointing the opposite way
(rotated 180 degrees), which makes the inner triangle's tips land exactly on
the midpoints of the outer triangle's sides.
-}
outerRadius : Float
outerRadius =
    innerRadius * 2


{-| Half-width of the square SVG viewBox, in user units. Large enough that
the big circle (radius `outerRadius`) sits comfortably inside with margin.
-}
viewBoxHalfExtent : Float
viewBoxHalfExtent =
    700


viewBoxMin : Float
viewBoxMin =
    Tuple.first center - viewBoxHalfExtent


viewBoxSize : Float
viewBoxSize =
    viewBoxHalfExtent * 2


{-| Vertices of an equilateral triangle centered at `center`, apex pointing
"up" (before rotation), computed directly from radius + rotation angle.
-}
triangleVertices : Float -> Float -> List ( Float, Float )
triangleVertices radius rotationDeg =
    let
        ( cx, cy ) =
            center
    in
    List.range 0 2
        |> List.map
            (\i ->
                let
                    angle =
                        degrees (rotationDeg + toFloat i * 120 - 90)
                in
                ( cx + radius * cos angle, cy + radius * sin angle )
            )


pointsAttr : List ( Float, Float ) -> String
pointsAttr points =
    points
        |> List.map (\( x, y ) -> String.fromFloat x ++ "," ++ String.fromFloat y)
        |> String.join " "


{-| Whether the circles/triangles are drawn as solid shapes (as on the
homepage) or as bare outlines with no fill at all (used where the graphic
is embedded over page content that shouldn't be covered).
-}
type Style
    = Filled
    | OutlineOnly


{-| The rotating triangle-and-circle graphic. `style` controls whether
shapes are filled or outline-only; `angle` (in degrees) drives the whole
animation; the inner triangle rotates clockwise with it, the outer triangle
rotates counter-clockwise at the same rate.
-}
view : Style -> Float -> Svg msg
view style angle =
    let
        ( cx, cy ) =
            center

        innerVertices =
            triangleVertices innerRadius angle

        outerRotation =
            180 - angle

        outerVertices =
            triangleVertices outerRadius outerRotation

        {- Since the outer triangle is regular and rotates about `center`,
           its apothem (perpendicular distance from center to each side) is
           rotation-invariant and equals `innerRadius`, so its sides are
           always tangent to the circle -- these are the points where the
           big triangle's border currently touches it.
        -}
        outerTouchPoints =
            triangleVertices innerRadius (outerRotation + 60)

        shapeFill =
            case style of
                Filled ->
                    circleFillColor

                OutlineOnly ->
                    "none"

        triangleFill =
            case style of
                Filled ->
                    backgroundColor

                OutlineOnly ->
                    "none"
    in
    svg
        [ SvgAttr.class "triangle"
        , SvgAttr.viewBox
            (String.join " "
                [ String.fromFloat viewBoxMin
                , String.fromFloat viewBoxMin
                , String.fromFloat viewBoxSize
                , String.fromFloat viewBoxSize
                ]
            )
        , SvgAttr.preserveAspectRatio "xMidYMid slice"
        ]
        ([ filledCircle style shapeFill cx cy outerRadius
         , filledPolygon style triangleFill outerVertices
         , filledCircle style shapeFill cx cy innerRadius
         ]
            ++ List.map (touchRing style) outerTouchPoints
            ++ List.map tipDot outerVertices
            ++ (filledPolygon style triangleFill innerVertices :: List.map tipDot innerVertices)
        )




filledCircle : Style -> String -> Float -> Float -> Float -> Svg msg
filledCircle style fill cx cy radius =
    circle
        [ SvgAttr.cx (String.fromFloat cx)
        , SvgAttr.cy (String.fromFloat cy)
        , SvgAttr.r (String.fromFloat radius)
        , SvgAttr.fill fill
        , SvgAttr.stroke strokeColor
        , SvgAttr.strokeWidth (strokeWidthFor style)
        ]
        []


filledPolygon : Style -> String -> List ( Float, Float ) -> Svg msg
filledPolygon style fill vertices =
    polygon
        [ SvgAttr.points (pointsAttr vertices)
        , SvgAttr.fill fill
        , SvgAttr.stroke strokeColor
        , SvgAttr.strokeWidth (strokeWidthFor style)
        ]
        []


tipDot : ( Float, Float ) -> Svg msg
tipDot ( x, y ) =
    circle
        [ SvgAttr.cx (String.fromFloat x)
        , SvgAttr.cy (String.fromFloat y)
        , SvgAttr.r tipDotRadius
        , SvgAttr.fill strokeColor
        ]
        []


{-| A shallow, hollow-looking ring marking where the big triangle's side is
currently tangent to the circle -- filled with the page background color so
it reads as a cut-out rather than a solid dot.
-}
touchRing : Style -> ( Float, Float ) -> Svg msg
touchRing style ( x, y ) =
    circle
        [ SvgAttr.cx (String.fromFloat x)
        , SvgAttr.cy (String.fromFloat y)
        , SvgAttr.r (String.fromFloat touchRingRadius)
        , SvgAttr.fill backgroundColor
        , SvgAttr.stroke strokeColor
        , SvgAttr.strokeWidth (strokeWidthFor style)
        ]
        []
