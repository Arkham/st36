module Train exposing (..)

import Bridges
import Cad exposing (Solid(..))
import Contact
import Gearing as G
import Lever
import Mainspring
import Workshop exposing (..)



-- Front projection at 59:14: hub, window and rim radii are 56, 128 and 154 px.


centreBlank gear z =
    let
        window i =
            profile (z - 0.02)
                0.28
                0
                (mapPath (rotate (degrees (39 + 72 * i)))
                    [ [ ( 1.989, -0.928 ), ( 2.264, -0.338 ), ( 2.264, 0.338 ) ]
                    , [ ( 1.989, 0.928 ), ( 1.92, 1.076 ), ( 1.984, 1.151 ) ]
                    , [ ( 2.087, 1.225 ) ]
                    , [ ( 4.094, 2.638 ), ( 4.181, 2.699 ), ( 4.252, 2.707 ) ]
                    , [ ( 4.302, 2.626 ), ( 5.285, 1.016 ), ( 5.285, -1.016 ) ]
                    , [ ( 4.302, -2.626 ), ( 4.252, -2.707 ), ( 4.181, -2.699 ) ]
                    , [ ( 4.094, -2.638 ) ]
                    , [ ( 2.087, -1.225 ), ( 1.984, -1.151 ), ( 1.92, -1.076 ) ]
                    ]
                )
                []
                []

        bore =
            Revolve
                { x = 0
                , y = 0
                , z = z
                , profile =
                    [ ( 0, -0.02 )
                    , ( 0.949, -0.02 )
                    , ( 0.949, 0 )
                    , ( 0.924, 0.025 )
                    , ( 0.924, 0.166 )
                    , ( 1.098, 0.166 )
                    , ( 1.098, 0.212 )
                    , ( 1.126, 0.24 )
                    , ( 1.126, 0.28 )
                    , ( 0, 0.28 )
                    ]
                }
    in
    Cut (plate z 0.24 (G.outline gear) []) (bore :: series 5 window)



-- The exposed stakes follow the pinion phase. The flange and land below
-- the web are inferred; neither reaches the working tooth band.


centreSeat pinion z base =
    let
        shoulder =
            Revolve
                { x = 0
                , y = 0
                , z = z
                , profile =
                    [ ( 0, base - z )
                    , ( 0.94, base - z )
                    , ( 0.94, -0.06 )
                    , ( 1.174, -0.035 )
                    , ( 1.196, -0.02 )
                    , ( 1.196, 0 )
                    , ( 0.918, 0 )
                    , ( 0.918, 0.166 )
                    , ( 1.087, 0.166 )
                    , ( 1.087, 0.186 )
                    , ( 0.918, 0.186 )
                    , ( 0.918, 0.246 )
                    , ( 0.874, 0.275 )
                    , ( 0.7, 0.275 )
                    , ( 0.656, 0.246 )
                    , ( 0.615, 0.246 )
                    , ( 0.57, 0.299 )
                    , ( 0.48, 0.299 )
                    , ( 0.427, 0.28 )
                    , ( 0, 0.28 )
                    ]
                }

        stake i =
            mapPath (rotate (pinion.angle + 2 * pi * i / toFloat pinion.n))
                [ [ ( 0.899, -0.159 ), ( 0.904, -0.098 ), ( 0.94, -0.098 ) ]
                , [ ( 0.997, -0.098 ), ( 1.051, -0.098 ), ( 1.071, -0.073 ) ]
                , [ ( 1.071, 0 ), ( 1.071, 0.073 ), ( 1.051, 0.098 ) ]
                , [ ( 0.997, 0.098 ), ( 0.94, 0.098 ), ( 0.904, 0.119 ) ]
                ]

        crown =
            Anglage { outline = List.concat (series pinion.n stake), zMin = z + 0.174, height = 0.062, bevel = 0.024 }
    in
    Cut (Fuse [ shoulder, crown ]) [ disc origin (base - 0.01) (z + 0.32 - base) 0.33 ]



-- One of five openings, centred on the X axis. Radii follow the third and
-- fourth wheels of ETA's 6497 drawings, which the ST3600 photographs match.


spokedWindow =
    [ [ ( 2.888, 1.513 ), ( 2.811, 1.62 ), ( 2.685, 1.641 ) ]
    , [ ( 2.595, 1.573 ) ]
    , [ ( 1.48, 0.762 ), ( 1.409, 0.714 ), ( 1.377, 0.61 ) ]
    , [ ( 1.41, 0.531 ), ( 1.539, 0.242 ), ( 1.539, -0.242 ) ]
    , [ ( 1.41, -0.531 ), ( 1.377, -0.61 ), ( 1.409, -0.714 ) ]
    , [ ( 1.48, -0.762 ) ]
    , [ ( 2.595, -1.573 ), ( 2.685, -1.641 ), ( 2.811, -1.62 ) ]
    , [ ( 2.888, -1.513 ), ( 3.381, -0.675 ), ( 3.381, 0.675 ) ]
    ]


spokedBlank gear z height =
    let
        size =
            gear.r / 4.105

        opening i =
            mapPath (\( x, y ) -> add gear.center (rotate (degrees (9 + 72 * i)) ( x * size, y * size ))) spokedWindow
    in
    Cut (plate z height (G.outline gear) [ circle gear.center 0.2 ]) (series 5 (\i -> profile (z - 0.02) (height + 0.04) 0 (opening i) [] []))



-- The third pinion is one bar: cut its full length, then turned down between
-- the working leaves and the wheel seat to let the fourth wheel's rim pass.


chamfered gear z height bore end =
    let
        ( x, y ) =
            gear.center

        ( near, far ) =
            if end > z + 0.01 then
                ( end + 0.01, end - 0.13 )

            else
                ( end - 0.01, end + 0.13 )
    in
    Cut (G.wheel gear z height bore) [ Revolve { x = x, y = y, z = 0, profile = [ ( gear.r * 0.8, near ), ( gear.r * 1.3, near ), ( gear.r * 1.3, far ) ] |> orderUp } ]


orderUp points =
    case points of
        [ a, b, c ] ->
            if Tuple.second c > Tuple.second a then
                [ a, b, c ]

            else
                [ a, c, b ]

        _ ->
            points


thirdWheel =
    let
        gear =
            G.third.input

        pinion =
            G.centre.output

        ( z, height ) =
            ( 0.26, 0.3 )

        shaft =
            arborBetween third
                ( -0.565, 0.121 )
                [ ( 0.121, -0.19 ), ( 0.133, -0.161 ), ( 0.163, -0.145 ), ( 0.29, -0.145 ), ( 0.31, -0.125 ), ( 0.31, z - 0.02 ), ( 0.198, z - 0.02 ), ( 0.198, z + height ), ( 0.316, z + height ), ( 0.316, 2.52 ), ( 0.3, 2.54 ), ( 0.16, 2.56 ), ( 0.132, 2.573 ), ( 0.12, 2.6 ) ]
                ( 2.98, 0.12 )
    in
    part "third" "Third wheel and pinion" (Fuse [ spokedBlank gear z height, shaft, steel (chamfered pinion 1.65 0.86 0.319 1.65), steel (chamfered pinion (z + height) 0.47 0.319 (z + height + 0.47)) ])


fourthWheel =
    let
        gear =
            G.fourth.input

        ( z, height ) =
            ( 1.16, 0.3 )

        foot =
            -0.05

        top =
            z + height

        shaft =
            arborBetween fourth
                ( -1.95, secondsFit )
                [ ( secondsFit, -0.19 ), ( secondsFit + 0.012, -0.165 ), ( 0.16, -0.15 ), ( 0.262, -0.15 ), ( 0.279, -0.133 ), ( 0.279, foot ), ( 0.198, foot ), ( 0.198, top ), ( 0.43, top ), ( 0.444, top + 0.014 ), ( 0.444, top + 0.05 ), ( 0.27, top + 0.05 ), ( 0.27, 2.54 ), ( 0.25, 2.56 ), ( 0.16, 2.56 ), ( 0.132, 2.573 ), ( 0.12, 2.6 ) ]
                ( 2.98, 0.12 )
    in
    part "fourth" "Fourth wheel · small seconds" (Fuse [ spokedBlank gear z height, shaft, steel (G.wheel G.third.output foot (z - foot) 0.2) ])



-- One stout bar from the bridge to the cannon pinion, stepped at each bearing.
-- The 18 leaves are shorter than ETA's twelve, as seen at 59:18.


centreWheel =
    let
        pinion =
            G.barrel.output

        ( foot, height ) =
            ( 1.31, 0.85 )

        bar =
            arborBetween origin
                ( -1.98, cannonLand )
                [ ( cannonLand, 0.03 ), ( 0.47, 0.03 ), ( 0.5, 0.06 ), ( 0.5, 0.49 ), ( 0.54, 0.49 ), ( 0.56, 0.51 ), ( 0.56, foot - 0.2 ), ( 0.73, foot - 0.2 ), ( 0.75, foot - 0.18 ), ( 0.75, foot ), ( 0.329, foot ), ( 0.329, 2.55 ) ]
                ( 2.98, 0.329 )

        -- Open at the dial end, as seen without the cannon pinion at 33:10.
        -- No view shows how deep the drilling runs.
        bore =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 0, -2.1 ), ( 0.29, -2.1 ), ( 0.29, -1.98 ), ( 0.26, -1.95 ), ( 0.26, 0.2 ), ( 0, 0.35 ) ] }

        shaft =
            pivotSteel (Cut bar [ bore ])
    in
    part "centre" "Centre wheel and pinion" (Fuse [ centreBlank G.centre.input centreRim, shaft, centreSeat pinion centreRim (foot + height), steel (G.wheel pinion foot height 0.33) ])


escapeWheel =
    let
        light i =
            mapPath (rotate (degrees (i * 90 + 8)))
                [ [ ( 0.63, 0.105 ) ]
                , [ ( 2.2, 0.105 ), ( 2.33, 0.105 ) ]
                , [ ( 2.317, 0.245 ), ( 2.204, 1.336 ), ( 1.336, 2.204 ) ]
                , [ ( 0.245, 2.317 ), ( 0.105, 2.33 ) ]
                , [ ( 0.105, 2.2 ) ]
                , [ ( 0.105, 0.63 ), ( 0.105, 0.525 ) ]
                , [ ( 0.215, 0.48 ), ( 0.34, 0.43 ), ( 0.43, 0.34 ) ]
                , [ ( 0.48, 0.215 ), ( 0.525, 0.105 ) ]
                ]

        rim =
            profile (1.26 + escapementLevel) 0.2 0 (List.concat (series 15 Contact.tooth)) (series 4 light) [ ( origin, 0.323 ) ]

        arbor =
            escapementStaff 0.06
                (0.407 + escapementLevel)
                (4.012 + deckLevel)
                [ ( 0.18, -0.183 ), ( 0.2, -0.16 ), ( 0.2, 0.51 ), ( 0.27, 0.55 ), ( 0.32, 0.58 ), ( 0.32, 0.84 ), ( 0.36, 0.84 ), ( 0.36, 0.87 ), ( 0.18, 0.87 ), ( 0.18, 1.72 ), ( 0.2, 1.74 ), ( 0.2, 2.54 ), ( 0.17, 2.612 ) ]
                ( 0.035 + escapementLevel, 4.415 + deckLevel )
    in
    part "escape" "Escape wheel and pinion" (Fuse [ place escape 0 (Contact.axis + (Lever.atAngle 0 0).escape) rim, place escape 0 0 arbor, G.wheel G.fourth.output 0.88 0.83 0.182 ])



-- The centre rim crosses over both the barrel lid and the balance.


centreRim =
    2.23


drumTeeth =
    { base = 2.79, height = 0.66 }


train =
    [ centreWheel
    , thirdWheel
    , fourthWheel
    , escapeWheel
    ]


motor =
    let
        -- The lid snaps into the open, dial side of the drum.
        cover =
            Revolve { x = Tuple.first barrel, y = Tuple.second barrel, z = 1.45, profile = [ ( 1.26, 0 ), ( 7.66, 0 ), ( 7.69, 0.03 ), ( 7.76, 0.105 ), ( 7.69, 0.18 ), ( 7.66, 0.21 ), ( 1.26, 0.21 ) ] }

        pack =
            Mainspring.nominal

        phase =
            Mainspring.phase

        core =
            Mainspring.coreRadius

        -- Recess the first wrap below the hook so the next coil clears it.
        relief a =
            let
                t =
                    clamp 0 1 (a / degrees 165)
            in
            0.16 * (1 - t * t * (3 - 2 * t))

        stations =
            series 420 (\i -> i / 36) ++ series 44 (\i -> 420 / 36 + i / 144) ++ series 17 (\i -> pack.turns - (16 - i) / 576)

        flank sign n =
            let
                angle =
                    2 * pi * n

                t =
                    clamp 0 1 ((n - pack.turns + 0.025) / 0.02)

                tail =
                    0.18 * t * t * (3 - 2 * t)

                r =
                    Mainspring.radiusAt pack n - relief angle + tail
            in
            polar origin (r + sign * Mainspring.thickness / 2) (phase + angle)

        strip =
            Ribbon { outer = List.map (flank 1) stations, inner = List.map (flank -1) stations, zMin = 1.72, height = 1.34 }

        eye =
            AlongX 2.39 (plate 1.42 0.365 (slot origin 0.37 0.57 |> List.map (rotate (pi / 2))) [])

        spring =
            place barrel 0 0 (Cut strip [ eye ])

        -- A fixed tongue catches in a short recess in the barrel wall.
        catch =
            plate 1.7 1.39 (arc barrel 7.9 (phase * 180 / pi - 7.25) (phase * 180 / pi + 0.6) 10 ++ arc barrel 7.65 (phase * 180 / pi + 0.6) (phase * 180 / pi - 7.25) 10) []

        -- One turned cup: the closed face and the teeth are toward the bridges.
        groove =
            Revolve { x = Tuple.first barrel, y = Tuple.second barrel, z = 1.45, profile = [ ( 7.6, 0.025 ), ( 7.7, 0.025 ), ( 7.775, 0.105 ), ( 7.7, 0.185 ), ( 7.6, 0.185 ) ] }

        drum =
            Fuse
                [ ring barrel 3.11 0.34 7.71 1.26
                , Cut (Fuse [ ring barrel 1.45 2 7.96 7.71, G.wheel G.barrel.input drumTeeth.base drumTeeth.height 7.9 ]) [ catch, groove ]
                ]

        spindle =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0, 0.54 )
                    , ( 0.48, 0.54 )
                    , ( 0.514, 0.574 )
                    , ( 0.514, 1.12 )
                    , ( 0.65, 1.2 )
                    , ( 0.65, 1.34 )
                    , ( 0.67, 1.386 )
                    , ( 0.728, 1.41 )
                    , ( 1.197, 1.41 )
                    , ( 1.24, 1.453 )
                    , ( 1.24, 1.705 )
                    , ( core - 0.047, 1.705 )
                    , ( core, 1.752 )
                    , ( core, 3.038 )
                    , ( core - 0.047, 3.085 )
                    , ( 1.24, 3.085 )
                    , ( 1.24, 3.821 )
                    , ( 1.197, 3.87 )
                    , ( 1.1, 3.87 )
                    , ( 1.1, 4.17 )
                    , ( 1.07, 4.2 )
                    , ( 0.9, 4.2 )
                    , ( 0.9, 4.748 )
                    , ( 0.835, 4.81 )
                    , ( 0, 4.81 )
                    ]
                }

        -- Mill the four drive flats into the journal, leaving the round corners.
        flat i =
            place origin 0 (i * pi / 2) (plate 4.42 0.54 (box ( 1.22, 0 ) 1 2.2) [])

        thread =
            threaded Bridges.ratchetScrew

        socket =
            place origin 5.21 (screwAngle barrel) (Thread { thread | major = thread.major + 0.024, minor = thread.minor + 0.024 })

        entry =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 0, 4.692 ), ( 0.53, 4.692 ), ( 0.645, 4.81 ), ( 0.645, 4.9 ), ( 0, 4.9 ) ] }

        shoulder =
            let
                station i =
                    let
                        a =
                            phase - 0.012 + i * 3 / 96
                    in
                    polar origin (core - relief (a - phase) - 0.003) a
            in
            plate 1.69 1.41 (series 97 station ++ arc origin 1.85 ((phase + 2.988) * 180 / pi) ((phase - 0.012) * 180 / pi) 28) []

        hook =
            plate 2.225 0.33 [ ( 1.42, -0.13 ), ( 1.63, -0.14 ), ( 1.716, -0.168 ), ( 1.716, -0.054 ), ( 1.61, 0.136 ), ( 1.42, 0.136 ) ] []

        arbor =
            place barrel 0 0 (Cut (Fuse [ Cut spindle [ shoulder ], hook ]) (series 4 flat ++ [ socket, disc origin 3.34 0.33 0.44, entry ]))
    in
    [ part "lid" "Barrel cover" cover
    , part "arbor" "Barrel arbor" arbor
    , part "spring" "Mainspring · fixed ends" spring
    , part "drum" "Barrel drum" drum
    ]


fork =
    let
        -- Local X points from the pallet staff to the roller, with the escape
        -- wheel straight behind. Outline from ETA's 6497 drawings.
        outline =
            [ [ ( 3.514, 0.25 ) ]
            , [ ( 3.974, 0.25 ) ]
            , [ ( 4.194, 0.513 ) ]
            , [ ( 3.43, 0.513 ), ( 3.391, 0.516 ), ( 3.336, 0.493 ) ]
            , [ ( 3.31, 0.464 ) ]
            , [ ( 3.129, 0.283 ), ( 3.085, 0.233 ), ( 2.992, 0.196 ) ]
            , [ ( 2.924, 0.203 ) ]
            , [ ( 0.57, 0.305 ), ( 0.489, 0.305 ), ( 0.396, 0.364 ) ]
            , [ ( 0.361, 0.437 ), ( 0.185, 0.747 ), ( 0.262, 1.179 ) ]
            , [ ( 0.534, 1.409 ), ( 0.609, 1.469 ), ( 0.646, 1.591 ) ]
            , [ ( 0.617, 1.683 ) ]
            , [ ( 0.491, 2.154 ), ( 0.483, 2.181 ), ( 0.456, 2.197 ) ]
            , [ ( 0.427, 2.189 ) ]
            , [ ( -0.305, 1.945 ), ( -0.383, 1.921 ), ( -0.443, 1.84 ) ]
            , [ ( -0.442, 1.76 ) ]
            , [ ( -0.422, 1.343 ) ]
            , [ ( -0.306, 1.095 ), ( -0.239, 0.971 ), ( -0.21, 0.75 ) ]
            , [ ( -0.243, 0.614 ) ]
            , [ ( -0.344, 0.062 ), ( -0.35, 0.02 ) ]
            , [ ( -0.348, -0.025 ) ]
            , [ ( -0.249, -1.414 ), ( -0.239, -1.488 ), ( -0.275, -1.589 ) ]
            , [ ( -0.328, -1.64 ) ]
            , [ ( -0.5, -1.825 ) ]
            , [ ( -0.719, -2.167 ), ( -0.756, -2.237 ), ( -0.74, -2.337 ) ]
            , [ ( -0.683, -2.393 ) ]
            , [ ( -0.154, -2.952 ), ( -0.134, -2.972 ), ( -0.103, -2.972 ) ]
            , [ ( -0.083, -2.954 ) ]
            , [ ( 0.239, -2.609 ), ( 0.33, -2.518 ), ( 0.347, -2.359 ) ]
            , [ ( 0.278, -2.253 ), ( 0.191, -2.123 ), ( 0.143, -1.885 ) ]
            , [ ( 0.174, -1.732 ) ]
            , [ ( 0.328, -0.628 ), ( 0.349, -0.45 ), ( 0.508, -0.305 ) ]
            , [ ( 0.687, -0.301 ) ]
            , [ ( 2.924, -0.204 ), ( 2.983, -0.198 ), ( 3.069, -0.227 ) ]
            , [ ( 3.113, -0.268 ) ]
            , [ ( 3.359, -0.474 ), ( 3.384, -0.498 ), ( 3.433, -0.516 ) ]
            , [ ( 3.468, -0.514 ) ]
            , [ ( 4.194, -0.514 ) ]
            , [ ( 3.974, -0.251 ) ]
            , [ ( 3.514, -0.251 ) ]
            ]

        seats =
            [ -1, 1 ]

        frame =
            Contact.axis - Lever.axis

        pocket side =
            let
                s =
                    Contact.stone side

                a =
                    atan2 (Tuple.second s.axis) (Tuple.first s.axis)
            in
            place (rotate frame s.locking) 0 (a + frame) (plate 1.46 0.25 (box ( 0.63, -s.width / 2 ) 1.33 (s.width + 0.008)) [])

        web =
            Cut (profile 1.48 0.19 0 outline [] [ ( origin, 0.15 ), ( ( 3.12, 0 ), 0.11 ) ]) (List.map pocket seats)

        stone side =
            ruby (profile 1.244 0.395 0.009 (List.map (rotate frame >> List.singleton) (Contact.pallet side)) [] [])

        guard =
            profile 1.16 0.105 0.011 [ [ ( 3.08, 0.15 ) ], [ ( 3.4, 0.114 ) ], [ ( 4.3, 0.114 ) ], [ ( 4.398, 0 ) ], [ ( 4.3, -0.114 ) ], [ ( 3.4, -0.114 ) ], [ ( 3.08, -0.15 ), ( 2.92, 0 ) ] ] [] []

        pivot =
            escapementStaff 0.082
                0.407
                1.762
                [ ( 0.149, 0.437 ), ( 0.17, 0.458 ), ( 0.17, 1.208 ), ( 0.205, 1.245 ), ( 0.205, 1.46 ), ( 0.235, 1.48 ), ( 0.15, 1.48 ), ( 0.15, 1.67 ), ( 0.201, 1.67 ), ( 0.201, 1.728 ), ( 0.168, 1.762 ) ]
                ( 0.035, 2.165 )
    in
    part "fork" "Pallet fork and stones" (place pallet 0 Lever.axis (Fuse ([ web, pivot, guard, disc ( 3.12, 0 ) 1.265 0.442 0.106, ring ( 3.12, 0 ) 1.287 0.193 0.155 0.106 ] ++ List.map stone seats)))
