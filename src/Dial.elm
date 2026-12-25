module Dial exposing (parts)

import Cad exposing (Solid(..))
import DialType
import Workshop exposing (..)



-- Outlines in the dial photograph's coordinate system. The stencil is cut through to the luminous carrier.


survey ( x, y ) =
    ( (x - 235) / 12.65, (y - 228) / 12.65 )


ink =
    Paint 0x00F3EEE0


line =
    DialType.line survey ink


dial =
    let
        face =
            -1.64

        backing =
            -1.19

        stations =
            [ 1, 2, 4, 5, 7, 8, 10, 11 ]

        radial centre i =
            rotate (degrees (30 * i)) >> add centre

        marker centre distance width len i =
            let
                end =
                    (len - width) / 2

                half y a =
                    circular (width / 2) a (a + 180) 2 |> mapPath (add ( 0, y - distance ))
            in
            mapPath (radial centre i) (half end 0 ++ half -end 180)

        markers =
            List.map (marker origin 12.66 0.69 4.25) stations
                ++ List.map (marker fourth 3.8 0.66 1.86) [ 0, 3, 6, 9 ]

        tick i =
            ink (plate (face - 0.015) 0.015 (List.map (radial fourth i) (box ( 0, -3.8 ) 0.135 1.48)) [])

        perimeter =
            List.take 16 (circular flangeRadius 0 360 16)

        aperture outline =
            Aperture { outline = outline, zMin = face - 0.01, height = backing - face + 0.02, bevel = 0.062 }

        front =
            Cut (profile face (backing - face) 0 perimeter [] [ ( origin, 1.08 ), ( fourth, 0.36 ) ]) (List.map aperture (markers ++ DialType.numerals survey))

        printing =
            List.map tick stations
                ++ line "NUMENOR" { top = 132, height = 15.3, tracking = 4.6 }
                ++ line "MAIRON" { top = 155, height = 14.6, tracking = 9.1 }
                ++ line "PALANTIRI" { top = 303, height = 14.7, tracking = 5.15 }

        carrier =
            lume (profile backing (dialSeat - backing) 0 perimeter [] [ ( origin, 1.1 ), ( fourth, 0.37 ) ])

        feet =
            List.map (\p -> gold (disc p dialSeat 2 0.56)) dialFeet
    in
    part "dial" "Sandwich dial" (Fuse ([ front ] ++ printing ++ [ carrier ] ++ feet))



-- Face the bevel toward the dial glass (-Z).


blade outline height bevel =
    place origin height 0 (AlongX 0 (AlongX 0 (Anglage { outline = outline, zMin = 0, height = height, bevel = bevel })))


hub r bore h =
    Revolve { x = 0, y = 0, z = 0, profile = [ ( bore, 0 ), ( bore + 0.052, -0.043 ), ( r - 0.09, -0.043 ), ( r, -0.004 ), ( r, h - 0.032 ), ( r - 0.036, h ), ( bore, h ) ] }


lume =
    Paint 0x00E5F1CD


hand id name z r bore len angle =
    let
        shoulder =
            sqrt (r * r - 0.73 * 0.73)

        body =
            [ [ ( -0.73, -shoulder ) ]
            , [ ( -0.69, 1.16 - len ) ]
            , [ ( 0, -len ) ]
            , [ ( 0.69, 1.16 - len ) ]
            , [ ( 0.73, -shoulder ), ( r, -0.72 ), ( r, -0.31 ) ]
            , [ ( r, 0 ), ( r, 0.5523 * r ), ( 0.5523 * r, r ) ]
            , [ ( 0, r ), ( -0.5523 * r, r ), ( -r, 0.5523 * r ) ]
            , [ ( -r, 0 ), ( -r, -0.31 ), ( -r, -0.72 ) ]
            ]

        window w =
            slot ( 0, -len / 2 - 0.13 ) w (len - 3.17)

        frame =
            Cut (blade body 0.137 0.103) [ disc origin -0.1 0.35 (bore + 0.172), plate -0.1 0.35 (window 0.71) [] ]

        paint =
            lume (plate 0.022 0.107 (window 0.706) [])

        pipe =
            Paint 0x008C959F (hub (bore + 0.171) bore 0.155)
    in
    part id name (place origin z (degrees angle) (Fuse [ frame, paint, pipe ]))


parts =
    let
        leaf =
            [ [ ( 0, -4.65 ), ( 0.8, -3.59 ), ( 0.82, -1.99 ) ]
            , [ ( 0.095, -0.77 ) ]
            , [ ( 0.095, -0.565 ) ]
            , [ ( -0.095, -0.565 ) ]
            , [ ( -0.095, -0.77 ), ( -0.82, -1.99 ), ( -0.8, -3.59 ) ]
            ]

        aperture inset =
            let
                tip =
                    -4.22 + inset

                heel =
                    -1.103 - inset

                w =
                    0.536 - inset
            in
            [ [ ( 0, tip ), ( w, -3.48 ), ( w, -1.965 ) ]
            , [ ( 0, heel ), ( -w, -1.965 ), ( -w, -3.48 ) ]
            ]

        pointer =
            Cut (blade leaf 0.097 0.045) [ profile -0.05 0.2 0 (aperture 0) [] [] ]

        fill =
            lume (profile 0.014 0.078 0 (aperture 0.004) [] [])

        seconds =
            place fourth -1.95 0 (Fuse [ Paint 0x00C2C8CE (hub 0.585 (secondsFit + 0.003) 0.24), pointer, fill, plate 0 0.09 (box ( 0, 1.05 ) 0.186 0.978) [], Revolve { x = 0, y = 1.63, z = 0, profile = [ ( 0, 0 ), ( 0.288, 0 ), ( 0.346, 0.043 ), ( 0.346, 0.102 ), ( 0, 0.102 ) ] } ])
    in
    [ part "secondsHand" "Small seconds hand" seconds
    , hand "minuteHand" "Minute hand" -2.33 1.32 (minuteFit + 0.003) 15.72 54
    , hand "hourHand" "Hour hand" -2.1 1.41 (hourFit + 0.003) 10.61 -55.5
    , dial
    ]
