module Plate exposing (..)

import Bridges exposing (barrelFeet, cockFoot, escapeFoot, forkFeet, forkGuides, trainFeet)
import Cad exposing (Solid(..), raise)
import Gearing as G
import Keyless exposing (jumper, leverScrew, yoke)
import Machining
import Workshop exposing (..)



-- Hole sections are drawn inward from the dial face, then set at its level.
-- Mouths and pilots were measured in three photographs registered to the rim.


turn ( x, y ) section =
    Revolve { x = x, y = y, z = 0, profile = section }


fromDial =
    List.map (raise dialSeat)



-- Past the bridge side for any tool drawn from the dial face.


through =
    2.5


drill p r =
    turn p [ ( 0, -0.1 ), ( r + 0.03, -0.1 ), ( r + 0.03, 0 ), ( r, 0.03 ), ( r, through ), ( 0, through ) ]



-- One sweep of the form tool: steep at the mouth, flattening into the pilot.


funnel p pilot =
    turn p
        [ ( 0, -0.1 )
        , ( 0.815, -0.1 )
        , ( 0.815, 0 )
        , ( 0.785, 0.03 )
        , ( 0.742, 0.24 )
        , ( 0.69, 0.4 )
        , ( 0.61, 0.54 )
        , ( pilot, 0.54 + (0.61 - pilot) * 0.7 )
        , ( pilot, through )
        , ( 0, through )
        ]



-- The floor of the pallet-bridge well is thinner, so its cups are shallower.


cup p pilot =
    turn p
        [ ( 0, -0.1 )
        , ( 0.765, -0.1 )
        , ( 0.765, 0 )
        , ( 0.737, 0.028 )
        , ( 0.69, 0.18 )
        , ( 0.6, 0.31 )
        , ( pilot, 0.31 + (0.6 - pilot) * 0.65 )
        , ( pilot, through )
        , ( 0, through )
        ]


stepped p outer inner =
    turn p
        [ ( 0, -0.1 )
        , ( outer + 0.04, -0.1 )
        , ( outer + 0.04, 0 )
        , ( outer, 0.04 )
        , ( outer, 0.7 )
        , ( inner, 0.7 + (outer - inner) * 0.6 )
        , ( inner, through )
        , ( 0, through )
        ]


caseSeat p =
    [ funnel p 0.421
    , place p 0 0 (Thread { minor = 0.443, major = 0.55, pitch = 0.2, turns = 4, zMin = 0.66 })
    ]



-- The screw sits off-centre in the recess, with its head just clear of the foot.


clampCentre ( x, y ) =
    if x > 0 then
        ( x + 0.62, y + 1.05 )

    else
        ( x + 0.8, y + 0.92 )



-- A broad cone guides the dial foot in from the front.


footSeat p =
    let
        q =
            clampCentre p
    in
    [ raise dialSeat (turn p [ ( 0, -0.1 ), ( 1.52, -0.1 ), ( 1.52, 0 ), ( 1.49, 0.03 ), ( 1.1, 0.2 ), ( 0.67, 0.35 ), ( 0.64, 0.37 ), ( 0.575, 0.42 ), ( 0.575, through ), ( 0, through ) ])
    , raise dialSeat (turn q [ ( 0, -0.1 ), ( 1.24, -0.1 ), ( 1.24, 0 ), ( 1.21, 0.03 ), ( 1.21, 0.33 ), ( 0.36, 0.42 ), ( 0.315, 0.45 ), ( 0.315, through ), ( 0, through ) ])
    , turn (clampRecess p)
        [ ( 0, 0.72 ), ( 1.79, 0.72 ), ( 1.83, 0.76 ), ( 1.83, 1.17 ), ( 1.86, 1.2 ), ( 1.86, 1.4 ), ( 0, 1.4 ) ]
    ]


clampRecess p =
    add p
        (if Tuple.first p > 0 then
            ( 0.24, 0.64 )

         else
            ( 0.54, 0.55 )
        )


clamp p =
    let
        q =
            clampCentre p
    in
    steel
        (Cut (turn q [ ( 0, 0.02 ), ( 0.25, 0.02 ), ( 0.302, 0.07 ), ( 0.302, 0.72 ), ( 0.57, 0.72 ), ( 0.6, 0.75 ), ( 0.6, 1.115 ), ( 0.55, 1.165 ), ( 0, 1.165 ) ])
            [ Machining.driverSlot q (screwAngle q) { radius = 0.6, width = 0.16, face = 1.165, floor = 1.0 } ]
        )


drillings =
    let
        -- Two of the feet land inside the keyless pocket, past the funnels.
        ( pocketed, open ) =
            List.partition (\( x, _ ) -> x > 10) (barrelFeet ++ trainFeet ++ [ cockFoot, escapeFoot ])
    in
    fromDial
        (List.map (\p -> funnel p 0.42) open
            ++ List.map (\p -> drill p 0.48) pocketed
            ++ List.map (\p -> cup p 0.4) forkFeet
            ++ List.map (\p -> cup p 0.443) forkGuides
            ++ List.map (\p -> funnel p 0.45) [ ( -16.32, -5.61 ), ( -13.74, -10.62 ), ( 0.76, -17 ), ( -6.98, 15.4 ), ( 8.4, -14.4 ), ( -11.55, 6.06 ) ]
            ++ [ funnel ( -16.95, 4.6 ) 0.3, funnel ( 16.95, -4.68 ) 0.4 ]
            ++ List.map (\( p, outer, inner ) -> stepped p outer inner)
                [ ( ( -14.37, 6.4 ), 1.5, 1.41 )
                , ( ( -4.3, 16.6 ), 1.03, 0.94 )
                , ( ( 5.99, -15.22 ), 1.03, 0.94 )
                , ( ( -17.12, -1.1 ), 1.03, 0.94 )
                ]
            ++ List.map (\( p, r ) -> drill p r)
                [ ( ( 12.9, -5.48 ), 1.44 )
                , ( ( 15.85, 4.63 ), 0.52 )
                , ( ( 15, -7.02 ), 0.55 )
                , ( ( 9.3, -8.1 ), 0.55 )
                , ( ( 8.44, 4.48 ), 0.55 )
                , ( ( -9.68, -7.29 ), 0.7 )
                , ( ( -7.64, -4.9 ), 0.9 )
                ]
        )
        ++ [ turn leverScrew [ ( 0, -1.2 ), ( 0.575, -1.2 ), ( 0.575, 1.12 ), ( 0.66, 1.205 ), ( 0.66, 1.4 ), ( 0, 1.4 ) ]
           , turn jumper [ ( 0, -1.2 ), ( 0.52, -1.2 ), ( 0.52, 1.03 ), ( 0.84, 1.03 ), ( 0.84, 1.18 ), ( 0.86, 1.2 ), ( 0.86, 1.4 ), ( 0, 1.4 ) ]
           ]
        ++ fromDial (List.concatMap caseSeat caseHoles)
        ++ List.concatMap footSeat dialFeet



-- Beside the drum the ledge is milled out through the rim, a little below its
-- turned surface. The two ends mirror about the line to the barrel's centre.


barrelGate =
    let
        axis =
            atan2 (Tuple.second barrel) (Tuple.first barrel)

        mirror ( x, y ) =
            rotate axis (rotate axis ( x, -y ))

        edge =
            [ ( 3.62, 16.2 ), ( 3.58, 20 ) ]

        floor =
            List.map List.singleton (edge ++ List.reverse (List.map mirror edge))

        -- Break the sharp corner where the ledge's wall meets each end.
        corner =
            [ [ ( 3.7, 17.4 ) ], [ ( 3.3, 17.4 ) ], [ ( 3.3, 17.49 ), ( 3.55, 17.54 ) ], [ ( 3.6, 17.78 ) ], [ ( 3.7, 17.78 ) ] ]
    in
    [ profile 0.91 0.5 0 floor [] []
    , profile 0.99 0.4 0 corner [] []
    , profile 0.99 0.4 0 (mapPath mirror corner) [] []
    ]



-- A pressed-in bush carries the barrel arbor's lower end.


barrelBush =
    ring barrel -0.9 0.53 bushRadius 0.53


bushRadius =
    1.08



-- Faces left with the rings of the turning tool: centre, inner and outer radius.


turnings =
    List.map (\angle -> ( scallop angle, 0, 1.535 )) scallops
        ++ List.map (\p -> ( clampRecess p, 0, 1.83 )) dialFeet
        ++ [ ( stemRecess, 0, 1.82 ), ( third, 0, 1.92 ), ( balance, 6.13, 7.75 ), ( barrel, 8.31, 9.21 ) ]


scallops =
    [ 22.5, 119.5, 147, 210, 285.5, 327.5 ]


scallop angle =
    polar origin 18.47 (degrees angle)


stemRecess =
    ( 7.97, 0 )


barrelWell =
    [ turn barrel
        [ ( 0, -0.41 )
        , ( 4, -0.41 )
        , ( 4.03, -0.44 )
        , ( 8.19, -0.44 )
        , ( 8.31, -0.32 )
        , ( 8.31, 1.06 )
        , ( 8.45, 1.2 )
        , ( 8.45, 1.5 )
        , ( 0, 1.5 )
        ]
    , raise dialSeat (drill barrel 0.6)
    , disc barrel -0.9 1 bushRadius
    , ring barrel 0.99 0.4 9.21 8.24
    ]
        ++ barrelGate



-- Registered at 25 px/mm, with the centre jewel at (480,480).


rear ( x, y ) =
    ( (x - 480) / 25, (480 - y) / 25 )



-- The pallet pocket is one pass of an end mill, below both neighbouring wells.
-- Its two centres come from the bare floor at 47:55.


palletPocket =
    let
        ( first, second ) =
            ( ( -9.2, -7.95 ), ( -7.25, -5.6 ) )

        ( dx, dy ) =
            ( Tuple.first second - Tuple.first first, Tuple.second second - Tuple.second first )

        heading =
            atan2 dy dx * 180 / pi

        cap p start =
            circular 1.91 start (start + 180) 2 |> mapPath (add p)
    in
    profile -0.22 1.7 0 (cap second (heading - 90) ++ cap first (heading + 90)) [] []


trainWell =
    let
        sweep z path =
            profile z 1.7 0 (mapPath rear path) [] []
    in
    [ sweep 0.2
        [ [ ( 112, 481 ), ( 112, 431 ), ( 132, 403 ), ( 165, 382 ) ]
        , [ ( 265, 318 ), ( 346, 269 ), ( 465, 325 ), ( 453, 418 ) ]
        , [ ( 453, 418 ), ( 442.5, 430 ), ( 422.5, 480 ) ]
        , [ ( 374, 513 ), ( 377.5, 532.5 ), ( 380, 555 ) ]
        , [ ( 366, 575 ), ( 356.2, 587.5 ) ]
        , [ ( 342.5, 597.5 ) ]
        , [ ( 300, 610 ) ]
        , [ ( 267.5, 605 ) ]
        , [ ( 149, 598 ), ( 114, 569 ), ( 112, 521 ) ]
        ]
    , sweep -0.09
        [ [ ( 114, 484 ), ( 113, 369 ), ( 267, 367 ), ( 289, 460 ) ]
        , [ ( 293, 500 ), ( 297, 540 ) ]
        , [ ( 302, 574 ) ]
        , [ ( 267.5, 642.5 ) ]
        , [ ( 195, 665 ), ( 157.5, 655 ), ( 135, 627.5 ) ]
        , [ ( 128.8, 588.8 ) ]
        ]
    , palletPocket

    -- The escape wheel turns below the bridge side; its teeth need this much.
    , turn escape [ ( 0, 0.5 ), ( 3.26, 0.5 ), ( 3.26, 1.4 ), ( 0, 1.4 ) ]
    , turn third [ ( 0, -0.178 ), ( 1.81, -0.178 ), ( 1.92, -0.068 ), ( 1.92, 0.162 ), ( 1.975, 0.217 ), ( 1.975, 1.4 ), ( 0, 1.4 ) ]
    , turn origin [ ( 0, 0.46 ), ( 2.5, 0.46 ), ( 2.54, 0.5 ), ( 2.54, 1.4 ), ( 0, 1.4 ) ]
    ]



-- Levels follow the shadowed walls at 48:10 and 46:50: the ring stands above
-- the pallet-bridge shelf, and the open sector at the rim sits below both.


balanceWell =
    let
        pocket floor path =
            profile floor 1.6 0 (mapPath (rear >> add ( -0.16, -0.24 )) path) [] []
    in
    [ turn balance [ ( 0, 0.16 ), ( 6.05, 0.16 ), ( 6.13, 0.24 ), ( 6.13, 0.92 ), ( 7.65, 0.92 ), ( 7.75, 1.02 ), ( 7.75, 1.4 ), ( 0, 1.4 ) ]
    , pocket 0.11
        [ [ ( 225, 885 ), ( 250, 837.5 ), ( 282.5, 823.8 ) ]
        , [ ( 330, 813.8 ) ]
        , [ ( 432.5, 848.2 ) ]
        , [ ( 453.8, 872.5 ) ]
        , [ ( 472.5, 890 ) ]
        , [ ( 475, 960 ) ]
        , [ ( 490, 1010 ) ]
        , [ ( 190, 1010 ) ]
        ]
    , pocket 0.13
        [ [ ( 440, 830 ) ]
        , [ ( 451, 827.5 ), ( 456.2, 837.5 ), ( 460.5, 852.5 ) ]
        , [ ( 458.8, 878.8 ) ]
        , [ ( 425, 852.5 ) ]
        ]
    , pocket 0.07
        [ [ ( 317.5, 645 ) ]
        , [ ( 346, 636.2 ) ]
        , [ ( 353.8, 653.8 ), ( 356.2, 658.8 ), ( 361.2, 658.2 ) ]
        , [ ( 365.8, 660.2 ) ]
        , [ ( 375, 667.5 ), ( 378.8, 670.8 ), ( 382.5, 670 ) ]
        , [ ( 391.2, 670 ), ( 425, 670 ), ( 451.2, 692.5 ) ]
        , [ ( 452.2, 724.5 ) ]
        , [ ( 458, 782.5 ), ( 459.5, 797.5 ), ( 457.5, 810 ) ]
        , [ ( 451, 827.5 ), ( 440, 847.5 ), ( 420, 861.2 ) ]
        , [ ( 392.5, 861.2 ), ( 365, 861.2 ), ( 340, 842.5 ) ]
        , [ ( 330, 813.8 ) ]
        , [ ( 323.2, 740.8 ) ]
        , [ ( 301.8, 718.8 ), ( 297.5, 715.5 ), ( 292.5, 714.5 ) ]
        , [ ( 285.2, 712.8 ) ]
        , [ ( 275, 685 ) ]
        ]
    , raise dialSeat (turn balance [ ( 0, -0.1 ), ( 1.42, -0.1 ), ( 1.42, 0 ), ( 1.268, 0.152 ), ( 1.268, through ), ( 0, through ) ])
    ]


bearing ( p, r ) =
    raise dialSeat (drill p (r + 0.005))



-- Keep an annular bearing surface under each wheel instead of a common floor.


wheelPocket p boss rim land floor =
    turn p [ ( 0, dialSeat - 0.15 ), ( rim + 0.092, dialSeat - 0.15 ), ( rim + 0.092, dialSeat ), ( rim, dialSeat + 0.092 ), ( rim, floor - 0.065 ), ( rim - 0.065, floor ), ( boss + 0.085, floor ), ( boss, floor - 0.06 ), ( boss, land ), ( 0, land ) ]


dialWells =
    [ -- The lever's hub swings past the recess wall at full pull.
      disc leverScrew -1.2 1.22 1.1
    , wheelPocket origin 2.12 4.66 -0.03 0.04
    , wheelPocket minute 2.98 4.3 -0.035 0.04
    , wheelPocket intermediate 1.19 2.34 0.115 0.19
    , wheelPocket setting 1.04 2.15 0.115 0.19
    , turn origin [ ( 0, -1.2 ), ( 1.055, -1.2 ), ( 1.055, 1.4 ), ( 0, 1.4 ) ]
    , profile -1.2
        1.25
        0
        (mapPath (rear >> Tuple.mapSecond negate)
            [ [ ( 571, 302 ), ( 608, 267 ), ( 651, 245 ), ( 704, 251 ) ]
            , [ ( 720, 262 ) ]
            , [ ( 770, 400 ) ]
            , [ ( 754, 420 ) ]
            , [ ( 719, 414 ), ( 702, 352 ), ( 629, 386 ) ]
            ]
        )
        []
        []
    ]
        ++ jumperRelief



-- The jumper crosses the cusps left between neighbouring recesses.


jumperRelief =
    [ ( ( 10.4, -2.29 ), 0.52 ), ( ( 6.82, -4.68 ), 0.12 ), ( ( 5.57, -1.48 ), 0.08 ), ( ( 12.2, -10.06 ), 0.12 ) ]
        |> List.map (\( p, r ) -> disc p -1.2 0.82 r)



-- The lever peg enters the stem groove through the open end of the pinion window.


leverTrack =
    profile -1.2
        1.76
        0
        [ [ ( 16.24, -0.43 ) ]
        , [ ( 17.39, -0.43 ), ( 17.727, -0.43 ), ( 18, -0.157 ) ]
        , [ ( 18, 0.18 ), ( 18, 0.517 ), ( 17.727, 0.79 ) ]
        , [ ( 17.39, 0.79 ) ]
        , [ ( 16.24, 0.79 ) ]
        ]
        []
        []


keylessWell =
    let
        cut depth path =
            profile -1.2 (depth + 1.2) 0 (mapPath (rear >> Tuple.mapSecond negate) path) [] []
    in
    [ cut 0.173
        [ [ ( 760, 425 ) ]
        , [ ( 696.2, 287.5 ), ( 680, 252.5 ), ( 695, 218.8 ) ]
        , [ ( 728.8, 218.8 ), ( 752.5, 218.8 ), ( 762.5, 230 ) ]
        , [ ( 775, 242.5 ), ( 787.5, 215 ), ( 827.5, 205 ) ]
        , [ ( 855, 236.2 ), ( 862.5, 247.5 ), ( 865, 257.5 ) ]
        , [ ( 862.5, 271.2 ), ( 820, 277.5 ), ( 812.5, 315 ) ]
        , [ ( 832.5, 331.2 ) ]
        , [ ( 846.2, 372.5 ) ]
        , [ ( 853.8, 396.2 ), ( 857.5, 405 ), ( 867.5, 406.2 ) ]
        , [ ( 882.5, 405.5 ), ( 917.5, 407.5 ), ( 932, 447.5 ) ]
        , [ ( 932.5, 485 ), ( 932.5, 550 ), ( 920, 600 ) ]
        , [ ( 902.5, 626.2 ), ( 887.5, 650 ), ( 867.5, 665.5 ) ]
        , [ ( 848.8, 666.2 ), ( 827.5, 665.5 ), ( 817.5, 651.2 ) ]
        , [ ( 810, 628.8 ), ( 806.2, 616.2 ), ( 762.5, 562.5 ) ]
        , [ ( 753.8, 535 ) ]
        ]

    -- The shelf round the hole beside the yoke stands above the main floor.
    , cut 0.11
        [ [ ( 820, 270 ) ]
        , [ ( 862.5, 271.2 ) ]
        , [ ( 863.8, 275 ), ( 877.5, 277.5 ), ( 882.5, 295 ) ]
        , [ ( 876.2, 312.5 ), ( 873.8, 317.5 ), ( 868.8, 320 ) ]
        , [ ( 868.8, 326.2 ), ( 870, 340 ), ( 863.8, 352.5 ) ]
        , [ ( 846.2, 372.5 ) ]
        , [ ( 820, 350 ) ]
        ]
    , cut 0.124
        [ [ ( 704, 245 ) ]
        , [ ( 716, 187 ), ( 700, 147 ), ( 748, 137 ) ]
        , [ ( 799, 180 ) ]
        , [ ( 786, 225 ) ]
        , [ ( 765, 277 ) ]
        ]
    , turn yoke [ ( 0, -1.2 ), ( 1.84, -1.2 ), ( 1.84, 0.275 ), ( 1.71, 0.405 ), ( 0.823, 0.405 ), ( 0.752, 0.334 ), ( 0, 0.334 ) ]
    , leverTrack
    ]


stemWindow =
    let
        edge =
            stemPilot.square - 0.05

        bore =
            stemPilot.radius + 0.016
    in
    [ Machining.spotface stemRecess plateTop 1.82 0.72
    , profile -1.2
        2.82
        0
        [ [ ( edge, -0.98 ) ]
        , [ ( edge + 0.26, -0.98 ) ]
        , [ ( edge + 0.26, -1.63 ) ]
        , [ ( 15.03, -1.63 ) ]
        , [ ( 15.03, -1.92 ) ]
        , [ ( 16.31, -1.92 ) ]
        , [ ( 16.31, 1.87 ) ]
        , [ ( 15.03, 1.87 ) ]
        , [ ( 15.03, 1.63 ) ]
        , [ ( edge + 0.26, 1.63 ) ]
        , [ ( edge + 0.26, 0.98 ) ]
        , [ ( edge, 0.98 ) ]
        ]
        []
        []
    , TurnedX { z = stemHeight, profile = [ ( 0, 9.5 ), ( bore, 9.5 ), ( bore, edge - 0.1 ), ( 0.316, edge + 0.002 ), ( 0, edge + 0.002 ) ] }
    , TurnedX { z = stemHeight, profile = [ ( 0, 16.26 ), ( stemChannel, 16.26 ), ( stemChannel, 18.9 ), ( 0, 18.9 ) ] }
    , plate stemHeight 0.6 (box ( 17.58, 0 ) 2.64 (2 * stemChannel)) []
    ]


base =
    let
        seats =
            [ ( third, 0.59 ), ( fourth, 0.59 ), ( escape, 0.45 ), ( pallet, 0.49 ) ]

        tools =
            barrelWell
                ++ balanceWell
                ++ trainWell
                ++ dialWells
                ++ keylessWell
                ++ stemWindow
                ++ List.map (\angle -> Machining.spotface (scallop angle) plateTop 1.535 0.196) scallops
                ++ List.map bearing seats
                ++ drillings

        -- The casing shoulder is turned into the outside wall below the flat dial face.
        blank =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile = [ ( 0, dialSeat ), ( flangeRadius, dialSeat ), ( flangeRadius, dialSeat + 0.5 ), ( bodyRadius, dialSeat + 0.5 ), ( bodyRadius, plateTop ), ( 0, plateTop ) ]
                }

        guidePost ( x, y ) =
            Revolve
                { x = x
                , y = y
                , z = 0
                , profile =
                    [ ( 0, 0.4 )
                    , ( 0.41, 0.4 )
                    , ( 0.44, 0.43 )
                    , ( 0.44, 0.78 )
                    , ( 0.562, 0.78 )
                    , ( 0.562, 0.905 )
                    , ( 0.52, 0.947 )
                    , ( 0.444, 0.947 )
                    , ( 0.444, 1.865 )
                    , ( 0.408, 1.922 )
                    , ( 0.357, 1.947 )
                    , ( 0.053, 1.947 )
                    , ( 0, 1.91 )
                    ]
                }

        pins =
            let
                post p face h r =
                    pivotSteel (Revolve { x = Tuple.first p, y = Tuple.second p, z = 0, profile = pivotEnd face r ++ [ ( r, h ), ( 0, h ) ] })
            in
            [ post setting -0.74 0.38 settingPostRadius, post yoke -0.56 0.9 0.56 ]
                ++ List.map (\q -> disc q -0.34 1.31 0.195) Keyless.springStops
                ++ [ post intermediate -0.74 0.42 settingPostRadius, post minute -0.56 0.77 0.31 ]
    in
    part "plate" "Mainplate" (Fuse (Cut blank (tools ++ pins) :: plateJewel origin 0.05 1.05 0.516 :: List.map (\( p, r ) -> plateJewel p escapementLevel r (pivotBore p)) seats ++ pins ++ List.map clamp dialFeet ++ [ barrelBush ] ++ List.map (guidePost >> raise escapementLevel) forkGuides))



-- Closed at the dial end; the centre post grips inside. The two full-diameter
-- lands guide the hour pipe. The waist and opposed
-- stakes are visible in the side-on ST36 teardown at 31:50.


cannonPinion =
    let
        sleeve =
            Revolve
                { x = 0
                , y = 0
                , z = 0
                , profile =
                    [ ( 0, -2.497 )
                    , ( 0.538, -2.427 )
                    , ( minuteFit, -2.392 )
                    , ( minuteFit, -2.116 )
                    , ( 0.636, -2.116 )
                    , ( 0.665, -2.086 )
                    , ( 0.665, -1.388 )
                    , ( 0.646, -1.353 )
                    , ( 0.57, -1.298 )
                    , ( 0.57, -0.779 )
                    , ( 0.645, -0.737 )
                    , ( 0.662, -0.707 )
                    , ( 0.662, -0.335 )
                    , ( 0.69, -0.303 )
                    , ( 0.537, -0.303 )
                    , ( 0.537, 0.015 )
                    , ( 0.43, 0.015 )
                    , ( 0.39, -0.025 )
                    , ( 0.39, -0.914 )
                    , ( cannonLand, -1.007 )
                    , ( cannonLand, -1.089 )
                    , ( 0.39, -1.182 )
                    , ( 0.39, -2.05 )
                    , ( 0, -2.05 )
                    ]
                }

        pinch angle =
            place origin 0 angle (AlongX -1.048 (plate -0.7 1.4 [ ( 0, 0.483 ), ( -0.112, 0.635 ), ( 0.112, 0.635 ) ] []))

        teeth =
            G.wheel G.cannon.output -0.303 0.263 0.54
    in
    Fuse [ teeth, Cut sleeve [ pinch 0, pinch pi ] ]


motion =
    [ part "hour" "Hour wheel" (Fuse [ G.wheel G.hour.input -0.82 0.21 (hourFit + 0.003), ring origin -2.1 1.49 hourFit 0.68 ])
    , part "cannon" "Cannon pinion" cannonPinion
    ]


keyless =
    Keyless.parts
