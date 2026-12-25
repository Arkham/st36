module Hairspring exposing (Rig, parts, pointer, regulator, rig, studCarrier)

import Cad exposing (Solid(..))
import Workshop exposing (..)



-- Mirror the spiral in the dial plane to approach the stud from the index side.


studAngle =
    degrees -220


regulatorAngle =
    degrees -168


studRadiusMm =
    4.61


curbRadiusMm =
    4.33


coilRadius =
    6.55 * 0.57


tau =
    2 * pi


radial r a =
    polar origin r a


springTurns : Float
springTurns =
    13


springStart : Float
springStart =
    studAngle + springTurns * tau + 0.55


type alias Rig =
    { inner : Float, outer : Float, start : Float, curb : Float, active : Float, sweep : Float, bend : Float }


rig : Rig
rig =
    { inner = 0.589, outer = coilRadius, start = -springStart, curb = curbRadiusMm, active = springStart - regulatorAngle, sweep = springStart - studAngle, bend = 0.46 }


spiralRibbonSolid : Float -> Float -> Solid
spiralRibbonSolid zMin height =
    let
        steps =
            round (springTurns * 64)

        r0 =
            rig.inner

        rEnd =
            coilRadius

        halfW =
            0.015

        startAngle =
            springStart

        -- The terminal bend passes between the curb pins before it reaches the stud.
        centerPoint i =
            let
                u =
                    toFloat i / toFloat steps

                remaining =
                    (1 - u) * (startAngle - studAngle)

                toPin =
                    regulatorAngle - studAngle

                transition =
                    clamp 0 1 (1 - (remaining - toPin) / rig.bend)

                weight =
                    transition * transition * (3 - 2 * transition)

                spiral =
                    r0 + (rEnd - r0) * u

                terminal =
                    studRadiusMm - (studRadiusMm - curbRadiusMm) * remaining / toPin

                r =
                    spiral + weight * (terminal - spiral)

                a =
                    studAngle + remaining
            in
            radial r a

        pts =
            List.range 0 steps |> List.map centerPoint

        tangents =
            let
                direction ( ax, ay ) ( bx, by ) =
                    atan2 (by - ay) (bx - ax)
            in
            List.map2 direction (centerPoint 0 :: List.take steps pts) (List.drop 1 pts ++ [ centerPoint steps ])

        side sign =
            List.map2 (\( x, y ) a -> ( x + sign * halfW * sin a, y - sign * halfW * cos a )) pts tangents
    in
    place balance 0 0 (Ribbon { outer = List.map (\( x, y ) -> ( x, -y )) (side -1), inner = List.map (\( x, y ) -> ( x, -y )) (side 1), zMin = zMin, height = height })


collet =
    let
        blank =
            Revolve { x = 0, y = 0, z = 3.32, profile = [ ( 0.433, 0 ), ( 0.643, 0 ), ( 0.67, 0.024 ), ( 0.67, 0.046 ), ( 0.574, 0.046 ), ( 0.574, 0.214 ), ( 0.67, 0.214 ), ( 0.67, 0.24 ), ( 0.65, 0.26 ), ( 0.433, 0.26 ), ( 0.402, 0.231 ), ( 0.402, 0.029 ) ] }

        slit =
            plate 3.29 0.32 [ ( -0.8, -0.074 ), ( -0.32, -0.028 ), ( -0.32, 0.028 ), ( -0.8, 0.074 ) ] []

        hole =
            disc ( 0.518, 0 ) 3.28 0.36 0.055

        peg =
            Revolve { x = 0.518, y = 0, z = 3.312, profile = [ ( 0, 0 ), ( 0.04, 0 ), ( 0.054, 0.014 ), ( 0.054, 0.265 ), ( 0.045, 0.278 ), ( 0, 0.278 ) ] }

        mount =
            place balance 0 -springStart
    in
    [ gold (mount (Cut blank [ slit, hole ])), pivotSteel (mount peg) ]



-- Three separate rings surround the shock housing. The stud carrier is lowest.
-- Above it the regulator is an open C, and the pointer's split ring grips inside
-- it, so moving the pointer drags the curb pins. ST36 teardown 41:00-42:00.


collar z =
    Revolve { x = 0, y = 0, z = z, profile = [ ( 2.102, 0.019 ), ( 2.125, 0 ), ( 2.397, 0 ), ( 2.427, 0.026 ), ( 2.427, 0.104 ), ( 2.397, 0.13 ), ( 2.125, 0.13 ), ( 2.102, 0.11 ) ] }


studCarrier =
    let
        axis =
            -studAngle

        mount =
            place balance 0 axis

        centre =
            ( studRadiusMm, 0 )

        plateArm =
            profile 4.55
                0.13
                0
                [ [ ( 2.28, 0.69 ), ( 2.52, 0.54 ), ( 2.58, 0.49 ) ]
                , [ ( 2.89, 0.49 ) ]
                , [ ( 4.54, 0.54 ), ( 4.96, 0.57 ), ( 5.105, 0.36 ) ]
                , [ ( 5.105, 0 ), ( 5.105, -0.36 ), ( 4.96, -0.57 ) ]
                , [ ( 4.54, -0.54 ) ]
                , [ ( 2.89, -0.49 ), ( 2.58, -0.49 ), ( 2.52, -0.54 ) ]
                , [ ( 2.28, -0.69 ) ]
                ]
                []
                []

        -- The long relief behind the post is open into the receiving eye.
        relief =
            plate 4.52 0.19 (slot origin 0.405 0.96 |> List.map (rotate (pi / 2) >> add ( 4.15, 0 ))) []

        slit =
            plate 4.52 0.19 (box ( 4.985, 0 ) 0.79 0.052) []

        carrier =
            Cut (Fuse [ collar 4.55, plateArm ]) [ disc centre 4.51 0.2 0.277, relief, slit ]

        cap =
            profile 4.68
                0.112
                0.018
                [ [ ( 4.23, 0.303 ), ( 4.23, 0.47 ), ( 4.39, 0.522 ) ]
                , [ ( 4.61, 0.522 ), ( 4.83, 0.522 ), ( 4.99, 0.47 ) ]
                , [ ( 4.99, 0.303 ) ]
                , [ ( 4.99, -0.303 ), ( 4.99, -0.47 ), ( 4.83, -0.522 ) ]
                , [ ( 4.61, -0.522 ), ( 4.39, -0.522 ), ( 4.23, -0.47 ) ]
                , [ ( 4.23, -0.303 ) ]
                ]
                []
                [ ( centre, 0.106 ) ]

        screw =
            Cut (disc centre 4.68 0.128 0.101) [ plate 4.768 0.08 (box centre 0.26 0.038) [] ]
    in
    Fuse [ mount carrier, mount cap, mount screw ]


studAssembly =
    let
        axis =
            -studAngle

        post =
            Revolve { x = 0, y = 0, z = 3.28, profile = [ ( 0, 0 ), ( 0.23, 0 ), ( 0.28, 0.045 ), ( 0.28, 0.988 ), ( 0.324, 1.033 ), ( 0.324, 1.25 ), ( 0.304, 1.27 ), ( 0.267, 1.27 ), ( 0.267, 1.4 ), ( 0, 1.4 ) ] }

        notch =
            plate 3.35 0.2 (box ( 0, -0.16 ) 0.103 0.41) []

        onPost =
            place (polar balance studRadiusMm axis) 0 (axis - 0.067)

        seat =
            ( 0.055, -0.115 )

        stud =
            onPost (Cut post [ notch, disc seat 3.245 0.39 0.036 ])

        lock =
            gold (onPost (disc seat 3.271 0.36 0.034))
    in
    [ stud, lock ]


pointer =
    let
        ring =
            Revolve { x = 0, y = 0, z = 4.68, profile = [ ( 2.102, 0.019 ), ( 2.125, 0 ), ( 2.29, 0 ), ( 2.31, 0.02 ), ( 2.31, 0.11 ), ( 2.29, 0.13 ), ( 2.125, 0.13 ), ( 2.102, 0.11 ) ] }

        arm =
            profile 4.68
                0.13
                0
                [ [ ( 2.2, 0.57 ), ( 2.36, 0.417 ), ( 2.56, 0.388 ) ]
                , [ ( 2.88, 0.365 ) ]
                , [ ( 6.785, 0.164 ), ( 6.988, 0.153 ), ( 7.025, 0.092 ) ]
                , [ ( 7.025, 0 ), ( 7.025, -0.092 ), ( 6.988, -0.153 ) ]
                , [ ( 6.785, -0.164 ) ]
                , [ ( 2.88, -0.365 ), ( 2.56, -0.388 ), ( 2.36, -0.417 ) ]
                , [ ( 2.2, -0.57 ) ]
                ]
                []
                []

        slit =
            place origin 0 pi (plate 4.66 0.18 (box ( 2.2, 0 ) 0.5 0.09) [])
    in
    place balance 0 pointerAngle (Cut (Fuse [ ring, arm ]) [ slit ])


regulator =
    let
        -- The open ends stop unevenly either side of the pointer.
        ( from, to ) =
            ( 21.5, 305.5 )

        ring =
            profile 4.68 0.13 0 (circular 2.56 from to 4 ++ circular 2.33 (to - 7) (from + 7) 4) [] []

        -- Split fork, rectangular gold key and centre pip: ST36 teardown 41:20.
        fork =
            profile 4.68
                0.13
                0
                [ [ ( 2.4, 0.68 ), ( 2.62, 0.45 ), ( 2.74, 0.448 ) ]
                , [ ( 3.18, 0.448 ), ( 3.95, 0.448 ), ( 4.08, 0.74 ) ]
                , [ ( 4.61, 0.74 ), ( 4.963, 0.74 ), ( 5.054, 0.68 ) ]
                , [ ( 5.054, 0.51 ) ]
                , [ ( 5.054, 0.282 ) ]
                , [ ( 4.155, 0.282 ), ( 4.01, 0.282 ), ( 3.98, 0.115 ) ]
                , [ ( 3.79, 0.115 ) ]
                , [ ( 3.58, 0.115 ), ( 3.417, 0.115 ), ( 3.417, -0.115 ) ]
                , [ ( 3.58, -0.115 ) ]
                , [ ( 3.79, -0.115 ), ( 3.98, -0.115 ), ( 4.01, -0.282 ) ]
                , [ ( 4.155, -0.282 ) ]
                , [ ( 5.054, -0.282 ) ]
                , [ ( 5.054, -0.51 ), ( 5.054, -0.68 ), ( 4.963, -0.74 ) ]
                , [ ( 4.61, -0.74 ), ( 4.08, -0.74 ), ( 3.95, -0.448 ) ]
                , [ ( 3.18, -0.448 ), ( 2.74, -0.448 ), ( 2.62, -0.45 ) ]
                , [ ( 2.4, -0.68 ) ]
                ]
                []
                []

        lever =
            Cut (Fuse [ ring, place origin 0 -regulatorAngle fork ]) []

        key =
            profile 4.811
                0.115
                0.018
                [ [ ( -0.429, 0.35 ), ( -0.57, 0.267 ), ( -0.57, -0.267 ) ]
                , [ ( -0.429, -0.35 ) ]
                , [ ( 0.429, -0.35 ), ( 0.57, -0.267 ), ( 0.57, 0.267 ) ]
                , [ ( 0.429, 0.35 ) ]
                ]
                []
                [ ( origin, 0.126 ) ]

        keyCentre =
            polar balance curbRadiusMm -regulatorAngle

        stem =
            place keyCentre 0 -regulatorAngle (plate 4.68 0.131 (box origin 0.53 0.37) [])

        pip =
            Revolve { x = 0, y = 0, z = 4.811, profile = [ ( 0, 0 ), ( 0.12, 0 ), ( 0.12, 0.119 ), ( 0.097, 0.143 ), ( 0.05, 0.143 ), ( 0, 0.113 ) ] }

        guard =
            gold (Fuse [ stem, place keyCentre 0 (degrees 145) key, place keyCentre 0 0 pip ])

        pin dr =
            pivotSteel (disc (polar balance (curbRadiusMm + dr) -regulatorAngle) 3.29 1.39 0.064)
    in
    Fuse [ place balance 0 0 lever, guard, pin 0.175, pin -0.175 ]


pointerAngle =
    degrees -27.5


parts =
    Fuse (spiralRibbonSolid 3.375 0.15 :: collet ++ studAssembly)
