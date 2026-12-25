module Bridges exposing (..)

import Cad exposing (Solid(..))
import Gearing as G
import Keyless
import Machining
import Workshop exposing (..)



-- Screw centres solved together from two perspective photographs of the
-- bridges, with the matching holes in the dial-side view as a third witness.


trainFeet =
    [ ( -12.83, 8.37 ), ( -15.84, 0.31 ), ( 11.52, -8.07 ) ]


barrelFeet =
    [ ( -7.76, 11.85 ), stemFoot ]


stemFoot =
    ( 14.63, 6.78 )


escapeFoot =
    ( -14.52, -7.29 )


cockFoot =
    ( 3.53, -15.52 )



-- Trace the inner sweeps in the 920 px mounted view. The turned perimeter
-- shares a single centre even where the case obscures the edge.


survey ( x, y ) =
    ( (x - 456) / 25, (450 - y) / 25 )


rimRadius =
    18.06


rim =
    circular rimRadius


sink ( x, y ) z r =
    Revolve { x = x, y = y, z = z, profile = [ ( 0, 0 ), ( r, 0 ), ( r, 4.445 - z ), ( r + 0.105, 4.55 - z ), ( r + 0.105, 4.69 - z ), ( 0, 4.69 - z ) ] }


bridge outline feet holes =
    let
        top =
            Anglage { zMin = 3.98, height = 0.57, bevel = 0.096, outline = outline }

        -- The tall screw heads sink into the pillars, clear of the drum teeth.
        foot ( x, y ) =
            Revolve { x = x, y = y, z = plateTop - deckLevel, profile = [ ( 0.66, 0 ), ( 0.935, 0 ), ( 0.98, 0.045 ), ( 0.98, 0.79 ), ( 1.4, 0.87 ), ( 1.4, 1.38 ), ( 1.08, 1.38 ), ( 1.08, 0.94 ), ( 0.66, 0.94 ) ] }
    in
    Fuse (Cut top (holes ++ List.map (\p -> sink p 3.87 1.08) feet) :: List.map foot feet)


screws id name points =
    List.indexedMap (\i p -> screw bridgeScrew (id ++ String.fromInt i) (name ++ " screw " ++ String.fromInt (i + 1)) p 4.54) points



-- Heads and lengths follow ETA's screws 902, 903, 905 and 906 where photographs of
-- the ST3600 agree; its bridges are drilled for a narrower shank. One screw serves
-- every bridge and the balance cock.


bridgeScrew =
    Form 1 1 3.01 0.41 0 0.18


crownScrew =
    Form 1.6 0.36 1.25 0.55 0 -0.2


ratchetScrew =
    Form 1.6 0.39 1.84 0.5 0.28 0.2


palletScrew =
    Form 0.8 0.39 1.86 0.39 0.22 0.15


jeweled outline feet seats =
    let
        cuts ( p, r ) =
            [ disc p 3.8 1 (r + 0.01), sink p 4.36 (r + 0.145) ]

        bearing ( p, r ) =
            jewel p
                4.06
                r
                (if p == origin then
                    0.346

                 else if p == escape then
                    pivotBore p

                 else
                    0.16
                )
    in
    Fuse (bridge outline feet (List.concatMap cuts seats) :: List.map bearing seats)


train =
    let
        outline =
            rim 134.3 192 2
                ++ mapPath survey
                    [ [ ( 24, 540 ), ( 90, 517 ), ( 178, 488 ) ]
                    , [ ( 260, 488 ), ( 321, 488 ), ( 360, 501 ) ]
                    , [ ( 419, 516 ), ( 496, 541 ), ( 538, 608 ) ]
                    , [ ( 545, 688 ), ( 545, 694 ) ]
                    , [ ( 551, 695 ), ( 636, 722 ), ( 704, 684 ) ]
                    , [ ( 790, 721 ) ]
                    ]
                ++ rim -38.2 -27 1
                ++ mapPath survey
                    [ [ ( 850, 646 ), ( 826, 632 ), ( 800, 620 ) ]
                    , [ ( 760, 606 ), ( 690, 584 ), ( 606, 560 ) ]
                    , [ ( 548, 427 ), ( 546, 420 ) ]
                    , [ ( 539, 418 ), ( 480, 405 ), ( 453, 371 ) ]
                    , [ ( 425, 357 ), ( 316, 331 ), ( 212, 260 ) ]
                    , [ ( 152, 145 ) ]
                    ]
    in
    screws "trainBolt" "Train bridge" trainFeet
        ++ [ part "trainBridge" "Train bridge" (jeweled outline trainFeet [ ( origin, 1.19 ), ( third, 1.03 ), ( fourth, 1.02 ) ]) ]


escapeBridge =
    let
        end =
            230.5

        tip =
            polar origin rimRadius (degrees end)

        -- Keep the bevel tangent to both the turned rim and the balance relief.
        outline =
            List.take 1 (rim 197 end 1)
                ++ [ [ tip, polar tip 0.72 (degrees (end + 90)), survey ( 190.84, 794 ) ] ]
                ++ mapPath survey
                    [ [ ( 185, 773 ), ( 162, 713 ), ( 175, 628 ) ]
                    , [ ( 219, 578 ), ( 238, 549 ), ( 216, 527 ) ]
                    , [ ( 186, 528 ), ( 146, 533 ), ( 78, 559 ) ]
                    , [ ( 28, 575 ) ]
                    ]
    in
    [ screw bridgeScrew "escapeBolt" "Escape bridge screw" escapeFoot 4.54
    , part "escapeBridge" "Escape wheel bridge" (jeweled outline [ escapeFoot ] [ ( escape, 0.99 ) ])
    ]



-- Fixed foot of the return wire, polar about the click.


clickAnchor =
    { radius = 2.18, angle = degrees 155 }



-- The foot bears on the side of a much larger hole.


springSocket =
    add click (rotate clickAnchor.angle ( clickAnchor.radius, 0.215 - clickBend ))


clickBend =
    0.14



-- The screw clamps to the bridge post, not to the thin sleeve around it.


crownSeat =
    let
        blank =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 0, 3.62 ), ( 0.99, 3.62 ), ( 1.08, 3.7 ), ( 1.08, 4.76 ), ( 1.02, 4.82 ), ( 0.666, 4.82 ), ( 0.61, 4.764 ), ( 0.61, 4.62 ), ( 0, 4.62 ) ] }

        t =
            threaded crownScrew

        tap =
            Thread { t | zMin = 5.18 + t.zMin, minor = t.minor + 0.028, major = t.major + 0.028 }
    in
    place crown 0 (screwAngle crown) (Cut blank [ tap, disc origin 3.86 0.12 0.49 ])



-- Around the crown wheel the bridge is solid down to the plate. It carries the
-- wheel's floor, clears the clutch and pinion, and closes the stem's channel.


crownBlock outline =
    let
        base =
            plateTop - deckLevel

        axis =
            stemHeight - deckLevel

        passage from to r =
            TurnedX { z = axis, profile = [ ( 0, from ), ( r, from ), ( r, to ), ( 0, to ) ] }
    in
    Cut (profile base 1.38 0 outline [] [])
        [ ring crown 2 3 40 6.3

        -- Its floor carries on over the edge of the drum, as a closed seat.
        , disc barrel 2 1.5 8.75
        , disc origin 2 3 6.4
        , disc crown crownFloor 1 4.72
        , disc crown 3.5 1 1.08
        , passage 11 15.12 1.32
        , passage 15.05 16.12 1.93
        , passage 16 19 stemChannel
        , disc Keyless.leverScrew 2 3 0.86
        , disc stemFoot 2 3 1.42
        ]


crownFloor =
    3.7


ratchetLand =
    6.18



-- Faces left with the rings of the turning tool: centre, inner and outer radius.


turnings =
    [ ( click, 0, 2.8 ), ( crown, 0, 4.72 ), ( barrel, ratchetLand, 7.01 ) ]


barrelBridge =
    let
        outline =
            rim 80.6 122 1
                ++ mapPath survey
                    [ [ ( 220, 98 ), ( 218, 122 ), ( 210, 169 ) ]
                    , [ ( 241, 206 ), ( 268, 242 ), ( 335, 289 ) ]
                    , [ ( 407, 316 ) ]
                    ]
                ++ circular 6.57 109 12.5 2
                ++ mapPath survey
                    [ [ ( 572, 423 ), ( 595, 469 ), ( 622, 499 ) ]
                    , [ ( 641, 511 ) ]
                    , [ ( 638, 519 ), ( 683, 558 ), ( 727, 564 ) ]
                    , [ ( 773, 576 ), ( 812, 585 ), ( 838, 602 ) ]
                    ]
                ++ rim -22.5 41.5 2
                ++ mapPath survey
                    [ [ ( 740, 181 ), ( 656, 196 ), ( 571, 153 ) ]
                    , [ ( 531, 60 ) ]
                    ]

        -- The ratchet and crown counterbores break through the swept edges.
        bed p r =
            disc p 4.32 0.37 r

        windingWindow =
            plate 3.5 1.2 (slot ( 15.55, 0 ) 1.02 3.7) []

        holes =
            [ disc barrel 3.8 1 1.12
            , disc crown 3.8 1 1.08
            , bed barrel 7.01

            -- The ratchet turns over a raised land; its teeth clear a deeper track.
            , ring barrel 4.26 0.1 7.01 ratchetLand
            , disc crown crownFloor 1 4.72
            , windingWindow
            , sink Keyless.leverScrew 3.9 0.63
            , sink click 4.22 2.8
            , disc click 3.8 1 0.28
            , disc springSocket 3.8 0.6 0.32
            ]
    in
    screws "barrelBolt" "Barrel bridge" barrelFeet ++ [ part "barrelBridge" "Barrel bridge" (Fuse [ bridge outline barrelFeet holes, crownSeat, ring click 4.22 0.58 0.68 0.41, ring click 4.22 0.25 0.98 0.681, ring click 4.22 0.035 1.45 0.981, Cut (crownBlock outline) [ windingWindow ] ]) ]


cock =
    let
        outline =
            rim -91 -51 1
                ++ mapPath survey
                    [ [ ( 743, 781 ), ( 740, 757 ), ( 704, 740 ) ]
                    , [ ( 654, 739 ), ( 562, 740 ), ( 469, 710 ) ]
                    , [ ( 414, 690 ), ( 403, 642 ), ( 347, 620 ) ]
                    , [ ( 304, 662 ), ( 275, 691 ), ( 289, 742 ) ]
                    , [ ( 341, 771 ), ( 363, 789 ), ( 414, 820 ) ]
                    , [ ( 431, 855 ), ( 436, 868 ), ( 437, 884 ) ]
                    , [ ( 440, 900 ) ]
                    ]

        -- The scale belongs to the cock, independent of the regulator setting.
        stroke offset radius direction length width =
            let
                angle =
                    degrees (-34.7 + offset)

                end =
                    (length - width) / 2

                rounded x start =
                    circular (width / 2 - 0.045) start (start + 180) 2
                        |> mapPath (add ( x, 0 ))

                tool =
                    Aperture
                        { outline = rounded end -90 ++ rounded -end 90
                        , zMin = -0.005
                        , height = 0.073
                        , bevel = 0.05
                        }
            in
            place (polar balance radius angle) 4.55 (angle + degrees direction) (AlongX 0 (AlongX 0 tool))

        graduation i =
            if i == 4 then
                stroke 0 7.255 0 0.69 0.181

            else
                stroke ((i - 4) * 2.18) 7.11 0 0.418 0.165

        cuts =
            [ disc balance 3.8 1 1.83

            -- A short milled flat shows either side of the pointer's root.
            , place (polar balance 2.7 (degrees -28.8)) 4.52 (degrees -28.8) (plate 0 0.1 (slot origin 1.3 2.5) [])
            , stroke 12.05 7.86 90 0.78 0.162
            , stroke -12.05 7.86 90 0.76 0.162
            , stroke -12.05 7.86 0 0.76 0.162
            ]
                ++ series 9 graduation
    in
    part "cock" "Balance cock" (bridge outline [ cockFoot ] cuts)



-- 46:50 teardown, crop 348 × 298 at (368,422), traced at 3×.
-- Register the bridge and the matching plate drillings to the pallet pivot.


forkTrace ( x, y ) =
    add pallet (rotate (degrees -38.5) ( (x - 190) / 75, (413 - y) / 75 ))


forkFeet =
    List.map forkTrace [ ( 555, 142 ), ( 517, 740 ) ]


guideDatum =
    forkTrace ( 389, 191 )


forkGuides =
    [ guideDatum, forkTrace ( 358, 658 ) ]


forkBridge =
    let
        outer =
            mapPath forkTrace
                [ [ ( 91, 410 ), ( 91, 368 ), ( 115, 343 ) ]
                , [ ( 155, 324 ), ( 227, 290 ), ( 253, 242 ) ]
                , [ ( 277, 164 ), ( 287, 131 ), ( 304, 112 ) ]
                , [ ( 335, 98 ), ( 409, 62 ), ( 483, 43 ) ]
                , [ ( 560, 43 ), ( 792, 43 ), ( 979, 218 ) ]
                , [ ( 979, 443 ), ( 979, 669 ), ( 792, 845 ) ]
                , [ ( 564, 845 ), ( 458, 845 ), ( 358, 807 ) ]
                , [ ( 280, 735 ), ( 253, 710 ), ( 245, 682 ) ]
                , [ ( 239, 641 ), ( 227, 559 ), ( 197, 528 ) ]
                , [ ( 138, 482 ), ( 108, 459 ), ( 91, 439 ) ]
                ]

        throat =
            mapPath forkTrace
                [ [ ( 275, 375 ), ( 277, 303 ), ( 360, 270 ) ]
                , [ ( 410, 330 ), ( 416, 337 ), ( 420, 337 ) ]
                , [ ( 430, 338 ) ]
                , [ ( 456, 340 ), ( 466, 341 ), ( 470, 338 ) ]
                , [ ( 478, 332 ), ( 536, 286 ), ( 608, 290 ) ]
                , [ ( 663, 345 ) ]
                , [ ( 775, 457 ), ( 831, 513 ), ( 832, 600 ) ]
                , [ ( 778, 655 ), ( 724, 711 ), ( 636, 712 ) ]
                , [ ( 581, 657 ) ]
                , [ ( 453, 527 ), ( 446, 520 ), ( 443, 519 ) ]
                , [ ( 434, 519 ) ]
                , [ ( 414, 518 ), ( 406, 518 ), ( 402, 520 ) ]
                , [ ( 395, 526 ), ( 343, 572 ), ( 268, 537 ) ]
                , [ ( 271, 464 ) ]
                ]

        -- The close bore fixes position. The other clears its pin by 50 um, so a
        -- small error in the spacing cannot bind.
        guide p =
            let
                pocket z h r =
                    disc p
                        z
                        h
                        (if p == guideDatum then
                            r

                         else
                            r + 0.035
                        )
            in
            [ pocket 1.06 1.0 0.46, pocket 1.917 0.11 0.566, pocket 1.063 0.115 0.522 ]

        deck =
            Anglage { outline = outer, zMin = 1.77, height = 0.19, bevel = 0.026 }

        opening =
            AlongX 1.965 (AlongX 0 (Aperture { outline = mapPath (Tuple.mapFirst negate) throat, zMin = 0, height = 0.22, bevel = 0.031 }))

        screwSeat ( x, y ) =
            Revolve { x = x, y = y, z = 0, profile = [ ( 0, 1.7 ), ( 0.86, 1.7 ), ( 0.86, 1.885 ), ( 0.935, 1.96 ), ( 0.935, 2.02 ), ( 0, 2.02 ) ] }

        screwCup ( x, y ) =
            Revolve { x = x, y = y, z = 0, profile = [ ( 0.41, 0.78 ), ( 1.08, 0.78 ), ( 1.12, 0.82 ), ( 1.12, 1.77 ), ( 0.86, 1.77 ), ( 0.86, 1.6 ), ( 0.41, 1.6 ) ] }

        pads =
            List.map (\p -> disc p 1.12 0.65 0.68) forkGuides

        blank =
            Cut (Fuse (deck :: pads)) ([ opening, disc pallet 1.72 0.3 0.55 ] ++ List.concatMap guide forkGuides ++ List.map screwSeat forkFeet)
    in
    List.indexedMap (\i p -> screw palletScrew ("forkBolt" ++ String.fromInt i) ("Pallet bridge screw " ++ String.fromInt (i + 1)) p 1.99) forkFeet ++ [ part "forkBridge" "Pallet bridge" (Fuse (jewel pallet 1.81 0.54 (pivotBore pallet) :: blank :: List.map screwCup forkFeet)) ]


clickWire angle =
    let
        ( cx, cy ) =
            click

        pin =
            clickPin.angle + angle

        sweep =
            2 * pi + pin - clickAnchor.angle

        bulge =
            clickBulge angle

        count =
            10

        -- The coil keeps its length by closing in as the pin travels.
        station s =
            let
                e =
                    s * s * (3 - 2 * s)

                a =
                    pin - sweep * s

                r =
                    clickPin.radius + (clickAnchor.radius - clickPin.radius) * e + bulge * sin (pi * s) ^ 2

                slope =
                    (clickAnchor.radius - clickPin.radius) * 6 * s * (1 - s) + bulge * pi * sin (2 * pi * s)
            in
            ( ( cx + r * cos a, cy + r * sin a ), ( slope * cos a + sweep * r * sin a, slope * sin a - sweep * r * cos a ) )

        coil i =
            let
                ( ( ax, ay ), ( ux, uy ) ) =
                    station (toFloat i / count)

                ( ( bx, by ), ( vx, vy ) ) =
                    station (toFloat (i + 1) / count)

                d =
                    3 * count
            in
            [ ( ax, ay, 4.35 ), ( ax + ux / d, ay + uy / d, 4.35 ), ( bx - vx / d, by - vy / d, 4.35 ), ( bx, by, 4.35 ) ]

        -- Both ends are turned over: up into the notch, down into the bridge.
        bend =
            clickBend

        curl s dir far =
            let
                ( ( x, y ), ( tx, ty ) ) =
                    station s

                n =
                    dir / sqrt (tx * tx + ty * ty)

                h =
                    0.5523 * bend

                ( ex, ey ) =
                    ( x + tx * n * bend, y + ty * n * bend )

                rise =
                    if far > 4.35 then
                        1

                    else
                        -1
            in
            { turn = [ ( x, y, 4.35 ), ( x + tx * n * h, y + ty * n * h, 4.35 ), ( ex, ey, 4.35 + rise * (bend - h) ), ( ex, ey, 4.35 + rise * bend ) ], leg = [ ( ex, ey, 4.35 + rise * bend ), ( ex, ey, far ) ] }

        top =
            curl 0 -1 4.73

        foot =
            curl 1 1 4.046
    in
    Wire
        { radius = 0.085
        , segments = [ List.reverse top.leg, List.reverse top.turn ] ++ List.map coil (List.range 0 (count - 1)) ++ [ foot.turn, foot.leg ]
        }


clickPin =
    { radius = 1.915, angle = degrees 69.6 }


clickBulge angle =
    0.02 - 0.78 * angle



-- The click turns on the boss; the screw's plain shoulder drops inside it and
-- only the thin end is threaded, as on ETA's screw 904.


clickScrew =
    let
        shoulder =
            Revolve { x = 0, y = 0, z = 0, profile = Machining.screwMeridian { rHead = 1.1, zClamp = -0.32, zTop = 0, chamfer = 0.04 } }

        shank =
            Revolve { x = 0, y = 0, z = 0, profile = [ ( 0, -0.89 ), ( 0.36, -0.89 ), ( 0.4, -0.85 ), ( 0.4, -0.46 ), ( 0.33, -0.42 ), ( 0.33, -0.3 ), ( 0, -0.3 ) ] }

        tail =
            Thread { pitch = 0.145, turns = 4, minor = 0.185, major = 0.26, zMin = -1.47 }
    in
    part "clickBolt" "Click screw" (place click 5.12 (screwAngle click) (Cut (Fuse [ shoulder, shank, tail ]) [ Machining.driverSlot origin 0 { radius = 1.1, width = 0.24, face = 0, floor = -0.2 } ]))



-- The working band is common to both wheels. The turned shoulder ends
-- inside the root circle, keeping the full tooth height available to the click.


windingWheel gear depth shoulder lip seat bore =
    let
        ( x, y ) =
            gear.center

        band =
            plate (4.79 - depth) depth (G.outline gear) []

        web =
            Revolve
                { x = x
                , y = y
                , z = 0
                , profile =
                    [ ( 0, 4.79 )
                    , ( lip, 4.79 )
                    , ( shoulder, 4.882 )
                    , ( seat + 0.068, 4.882 )
                    , ( seat, 4.82 )
                    , ( 0, 4.82 )
                    ]
                }
    in
    Cut (Fuse [ band, web ]) [ bore ]


power =
    let
        ratchet =
            windingWheel G.winding.input 0.34 5.61 6.19 1.64 (plate 4.3 0.67 (box barrel 1.46 1.46) [])

        -- One continuous edge from the loose click: spring notch, corner,
        -- slim beak, then the flat that rests on the teeth.
        body =
            mapPath (\( x, y ) -> ( (x - 1187) * 0.01512, (189 - y) * 0.01512 ))
                [ [ ( 1048, 118.5 ) ]
                , [ ( 1104, 121 ), ( 1118.4, 121 ), ( 1130, 109.4 ) ]
                , [ ( 1130, 95 ), ( 1130, 88 ), ( 1127, 81 ) ]
                , [ ( 1122, 76 ) ]
                , [ ( 1107, 60 ), ( 1102, 55 ), ( 1104, 50 ) ]
                , [ ( 1110, 46 ), ( 1156, 21 ), ( 1210, 21 ) ]
                , [ ( 1255, 43 ), ( 1262, 46 ), ( 1265, 50 ) ]
                , [ ( 1265, 57 ) ]
                , [ ( 1268.5, 154 ), ( 1269, 168 ), ( 1278, 179.5 ) ]
                , [ ( 1292, 179.5 ) ]
                , [ ( 1298, 178.5 ), ( 1307.5, 178 ), ( 1312, 182.5 ) ]
                , [ ( 1312, 189 ), ( 1312, 195.5 ), ( 1307.5, 199 ) ]
                , [ ( 1300, 199 ) ]
                , [ ( 1293, 199.5 ), ( 1280, 200.5 ), ( 1266, 209 ) ]
                , [ ( 1259, 220 ) ]
                , [ ( 1169, 342 ), ( 1165, 347 ), ( 1160, 349 ) ]
                , [ ( 1155, 348 ), ( 1079, 333 ), ( 1025.5, 266 ) ]
                , [ ( 1025.5, 189 ), ( 1025.5, 166 ), ( 1030, 144 ) ]
                , [ ( 1039, 123 ), ( 1041, 119 ), ( 1044, 118.4 ) ]
                ]

        pawl =
            place click 0 clickRest (Cut (Anglage { zMin = 4.47, height = 0.318, bevel = 0.024, outline = body }) [ disc origin 4.43 0.43 0.695 ])

        spring =
            clickWire 0
    in
    [ screw ratchetScrew "ratchetBolt" "Ratchet wheel screw" barrel 5.21
    , part "ratchet" "Ratchet wheel" ratchet
    , clickScrew
    , part "click" "Click" pawl
    , part "clickSpring" "Click spring" spring
    , screw crownScrew "crownBolt" "Crown wheel screw · left thread" crown 5.18
    , part "crownWheel" "Crown wheel" (Cut (windingWheel G.winding.output 1.05 3.39 3.86 1.655 (disc crown 3.7 1.3 1.3)) [ disc crown 3.7 0.36 4.05 ])
    , part "washer" "Crown wheel sleeve" (Revolve { x = Tuple.first crown, y = Tuple.second crown, z = 0, profile = [ ( 1.13, 3.7 ), ( 1.22, 3.7 ), ( 1.25, 3.73 ), ( 1.25, 4.77 ), ( 1.22, 4.8 ), ( 1.12, 4.8 ), ( 1.09, 4.77 ), ( 1.09, 3.74 ) ] })
    ]
