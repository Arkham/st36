module Oscillator exposing (parts)

import Cad exposing (Solid(..), raise)
import Hairspring
import Lever
import Workshop exposing (..)



-- Radii and heights are in the balance-staff frame. The angular datum for
-- the jewel is the fork line at mid-lift, not the phase of a wheel arm.


turned points =
    Revolve { x = 0, y = 0, z = 0, profile = points }


wheel =
    let
        rim =
            turned
                [ ( 6.065, 2.498 )
                , ( 6.133, 2.43 )
                , ( 6.48, 2.43 )
                , ( 6.55, 2.5 )
                , ( 6.55, 3.03 )
                , ( 6.52, 3.076 )
                , ( 6.47, 3.1 )
                , ( 6.145, 3.1 )
                , ( 6.09, 3.073 )
                , ( 6.065, 3.03 )
                ]

        -- The arm narrows in the middle and flares into a wide tangent root.
        opening =
            let
                reflect ( x, y ) =
                    rotate (degrees 120) ( x, -y )

                inner =
                    ( 0.95, 0.34 )

                waist =
                    ( 4.17, 0.25 )

                shoulder =
                    ( 5.45, 0.438 )

                tangent =
                    polar origin 6.043 (degrees 10)
            in
            [ [ inner, ( 1.61, 0.218 ), ( 3.29, 0.204 ) ]
            , [ waist, ( 4.93, 0.29 ), ( 5.198, 0.367 ) ]
            , [ shoulder, ( 5.847, 0.55 ), ( 6.01, 0.721 ) ]
            ]
                ++ List.take 4 (circular 6.043 10 110 4)
                ++ mapPath reflect
                    [ [ tangent, ( 6.01, 0.721 ), ( 5.847, 0.55 ) ]
                    , [ shoulder, ( 5.198, 0.367 ), ( 4.93, 0.29 ) ]
                    , [ waist, ( 3.29, 0.204 ), ( 1.61, 0.218 ) ]
                    , [ inner, ( 0.46, 0.433 ), reflect ( 0.46, 0.433 ) ]
                    ]

        window i =
            profile 2.52 0.39 0 (mapPath (rotate (degrees (77 + i * 120))) opening) [] []

        web =
            Cut (ring origin 2.56 0.31 6.065 0.4) (series 3 window)

        boss =
            turned [ ( 0.4, 2.87 ), ( 0.735, 2.87 ), ( 0.705, 2.899 ), ( 0.665, 2.915 ), ( 0.458, 2.915 ), ( 0.4, 2.895 ) ]
    in
    Fuse [ rim, web, boss ]



-- The rounded tips clear each endstone by 0.01 mm. The cones run out
-- before the pierced jewels; neither shoulder enters a straight bore.


staff =
    arborBetween origin
        ( -0.74, 0.06 )
        (arc ( 0.21, -0.331 ) 0.15 180 98 10
            ++ [ ( 0.238, -0.17 )
               , ( 0.238, 0.36 )
               , ( 0.27, 0.394 )
               , ( 0.36, 0.43 )
               , ( 0.394, 0.462 )
               , ( 0.394, 1.488 )
               , ( 0.53, 1.488 )
               , ( 0.548, 1.496 )
               , ( 0.548, 1.51 )
               , ( 0.4, 1.51 )
               , ( 0.4, 1.866 )
               , ( 0.515, 1.866 )
               , ( 0.515, 1.885 )
               , ( 0.481, 1.909 )
               , ( 0.4, 1.909 )
               , ( 0.4, 2.202 )
               , ( 0.369, 2.233 )
               , ( 0.255, 2.233 )
               , ( 0.232, 2.263 )
               , ( 0.232, 2.365 )
               , ( 0.21, 2.388 )
               ]
            ++ arc ( 0.21, 2.54 ) 0.15 -99 -180 10
        )
        ( 2.98, 0.06 )


roller =
    let
        d =
            Lever.rollerRadius

        -- Clip the outward face to a chord, leaving the curved back in the table.
        jewel radius z h =
            plate z h (arc ( d, 0 ) radius 67 293 36) []

        table =
            turned
                [ ( 0.396, 1.83 )
                , ( 1.341, 1.83 )
                , ( 1.39, 1.879 )
                , ( 1.39, 2.027 )
                , ( 1.36, 2.064 )
                , ( 1.29, 2.08 )
                , ( 0.65, 2.08 )
                , ( 0.6, 2.106 )
                , ( 0.46, 2.106 )
                , ( 0.396, 2.074 )
                ]

        safety =
            turned
                [ ( 0.396, 1.11 )
                , ( 0.637, 1.11 )
                , ( 0.668, 1.141 )
                , ( 0.668, 1.255 )
                , ( 0.643, 1.28 )
                , ( 0.53, 1.28 )
                , ( 0.499, 1.32 )
                , ( 0.499, 1.79 )
                , ( 0.54, 1.83 )
                , ( 0.396, 1.83 )
                ]

        passingHollow =
            disc ( 0.822, 0 ) 1.07 0.26 0.352
    in
    place balance
        0
        (Lever.axis + pi)
        (raise escapementLevel <| Fuse [ Cut table [ jewel 0.205 1.78 0.38 ], Cut safety [ passingHollow ], ruby (jewel 0.2 1.31 0.761) ])


parts =
    let
        local =
            place balance 0 0
    in
    [ part "index" "Regulator pointer" (raise deckLevel Hairspring.pointer)
    , part "regulator" "Regulator and curb pins" (raise deckLevel Hairspring.regulator)
    , part "studCarrier" "Stud carrier" (raise deckLevel Hairspring.studCarrier)
    , part "hairspring" "Hairspring, collet and stud" (raise deckLevel Hairspring.parts)
    , part "balance" "Balance wheel" (raise balanceLevel (local wheel))
    , part "staff" "Balance staff and double roller" (Fuse [ local staff, roller ])
    ]
