module RadialMenu exposing (activeReferenceAngleFor, stepAngleFor, view)

import Html exposing (Html, button, div, text)
import Html.Attributes exposing (class, style)
import Html.Events exposing (onClick)


{-| The big circle in `TriangleGraphic` has radius `outerRadius` (408) user
units, drawn in a viewBox of size `viewBoxSize` (1400) which, thanks to
`preserveAspectRatio="xMidYMid slice"`, is scaled so 1400 user units always
maps to 100vmax on screen. So the circle's on-screen radius is always this
many vmax, regardless of window size/aspect ratio.
-}
circleRadiusVmax : Float
circleRadiusVmax =
    408 / 1400 * 100


{-| Items sit a bit outside the circle's own radius, on its right-hand side.
-}
itemRadiusVmax : Float
itemRadiusVmax =
    circleRadiusVmax * 1.35


{-| The base spacing between adjacent item positions at rest on desktop --
one full "step" of rotation moves the active item from one slot to the next.
Ticks are always drawn at multiples of this.
-}
stepAngle : Float
stepAngle =
    20


{-| The spacing between adjacent items for a given item count. On mobile,
the items are spread evenly around the *entire* circle (360 / count), so a
single scroll step -- which rotates by exactly this amount -- always lands
on the next item. On desktop they stay close together at the base
`stepAngle`, near the title.
-}
stepAngleFor : Bool -> Int -> Float
stepAngleFor isMobile itemCount =
    if isMobile then
        360 / toFloat itemCount

    else
        stepAngle


{-| Angles (degrees, standard trig convention) at which the items sit at
rest, spread evenly starting at 0 degrees (due right of center, in line
with the title).
-}
itemAnglesFor : Bool -> Int -> List Float
itemAnglesFor isMobile itemCount =
    let
        spacing =
            stepAngleFor isMobile itemCount
    in
    List.range 0 (itemCount - 1) |> List.map (\i -> toFloat i * spacing)


{-| The angle a fully-active item sits at: due right (0 degrees, in line
with the title) on desktop, but below the circle (90 degrees) on mobile,
where that's the more natural "front" position given how the labels are
laid out radially there.
-}
activeReferenceAngleFor : Bool -> Float
activeReferenceAngleFor isMobile =
    if isMobile then
        90

    else
        0


{-| Half the spacing between items -- used to decide which item currently
counts as "active" (closest to `activeReferenceAngleFor`) after rotation is
applied.
-}
activeThresholdFor : Bool -> Int -> Float
activeThresholdFor isMobile itemCount =
    stepAngleFor isMobile itemCount / 2


{-| Every fixed slot around the circle, at every multiple of `stepAngle` --
this is what a tick mark is drawn at, so you can see the full set of
positions (both occupied and empty) spin as the menu rotates.
-}
allSlotAngles : List Float
allSlotAngles =
    List.range 0 (floor (360 / stepAngle) - 1)
        |> List.map (\i -> toFloat i * stepAngle)


{-| `isMobile` triples the spacing between items (see `itemAnglesFor`).
`rotation` (in degrees) is an extra offset added to every item's angle,
driven by scrolling. `items` are (label, msg) pairs, one per position in
`itemAnglesFor isMobile` (in order); `msg` fires when that item is clicked.
-}
view : Bool -> Float -> List ( String, msg ) -> Html msg
view isMobile rotation items =
    let
        itemCount =
            List.length items
    in
    div [ class "radial-menu" ]
        (List.map (tick rotation) allSlotAngles
            ++ List.map2
                (itemButton isMobile
                    (activeReferenceAngleFor isMobile)
                    (activeThresholdFor isMobile itemCount)
                    rotation
                )
                (itemAnglesFor isMobile itemCount)
                items
        )


{-| Every element sits inside an "arm": a zero-size pivot at the menu's
center whose only transform is `rotate(angle)`, transitioned. The item/tick
itself then just sits at a constant offset (`left: <radius>`) inside that
already-rotated arm. This way the *only* thing that ever animates is the
rotate() angle -- the browser interpolates that single number directly
along the circle, instead of interpolating a `translate(x, y)` endpoint
which would cut straight through the center as a chord.
-}
arm : Float -> List (Html msg) -> Html msg
arm angle content =
    div
        [ class "radial-menu-arm"
        , style "transform" ("rotate(" ++ String.fromFloat angle ++ "deg)")
        ]
        content


tick : Float -> Float -> Html msg
tick rotation baseAngle =
    let
        angle =
            baseAngle + rotation

        radius =
            circleRadiusVmax * 1.1
    in
    arm angle
        [ div
            [ class "radial-menu-tick"
            , style "left" (String.fromFloat radius ++ "vmax")
            ]
            []
        ]


{-| Normalize an angle to the range (-180, 180], so we can measure how close
it is to 0 regardless of how many full turns of rotation have accumulated.
-}
normalizeAngle : Float -> Float
normalizeAngle angle =
    let
        wrapped =
            angle - 360 * toFloat (round (angle / 360))
    in
    wrapped


itemButton : Bool -> Float -> Float -> Float -> Float -> ( String, msg ) -> Html msg
itemButton isMobile activeReferenceAngle activeThreshold rotation baseAngle ( label, msg ) =
    let
        angle =
            baseAngle + rotation

        normalized =
            normalizeAngle angle

        isActive =
            abs (normalizeAngle (angle - activeReferenceAngle)) < activeThreshold

        {- When the item's current angle points into the lower/left half of
           the circle, a plain horizontal label would render upside-down.
           Flip it 180 degrees around its own anchor point so it always
           reads upright, regardless of where it currently sits.
        -}
        isFlipped =
            normalized > 90 || normalized < -90

        itemTransform =
            if isMobile then
                {- On mobile, labels are read radially instead of
                   horizontally: rotating by a constant -90 degrees (on top
                   of the arm's own rotation, which already equals `angle`)
                   makes the text's "up" direction always point toward the
                   center, regardless of where the item currently sits.
                   Centering fully on the anchor point (rather than just
                   anchoring the left edge) keeps the label balanced across
                   the radial line instead of hanging off to one side of it.
                -}
                "translate(-50%, -50%) rotate(-90deg)"

            else
                "translate(0, -50%)"
                    ++ (if isFlipped then
                            " rotate(180deg)"

                        else
                            ""
                       )
    in
    arm angle
        [ button
            [ class
                (if isActive then
                    "radial-menu-item radial-menu-item--active"

                 else
                    "radial-menu-item"
                )
            , style "left" (String.fromFloat itemRadiusVmax ++ "vmax")
            , style "transform" itemTransform
            , onClick msg
            ]
            [ text label ]
        ]
