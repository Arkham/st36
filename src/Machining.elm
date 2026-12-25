module Machining exposing (driverSlot, screwMeridian, spotface)

import Cad exposing (Solid(..))



-- Spotface, driver and turned head profile from seiko-7009/src/Machining.elm.


spotface ( x, y ) top radius depth =
    Cylinder { x = x, y = y, zMin = top - depth, height = depth + 0.02, radius = radius, bore = 0 }


{-| A straight blade bears on parallel walls below the broken edges.
The floor is above the face on the dial side, below it on the back.
-}
driverSlot : ( Float, Float ) -> Float -> { radius : Float, width : Float, face : Float, floor : Float } -> Solid
driverSlot ( x, y ) angle cut =
    let
        depth =
            abs (cut.face - cut.floor)

        half =
            cut.width / 2

        bevel =
            min (depth * 0.16) (cut.width * 0.09)

        wall side =
            let
                inward =
                    if cut.floor > cut.face then
                        -1

                    else
                        1
            in
            [ ( inward * depth, side * half )
            , ( inward * bevel, side * half )
            , ( 0, side * (half + bevel) )
            , ( -inward * 0.04, side * (half + bevel) )
            ]
    in
    Transform
        { x = x
        , y = y
        , z = cut.face
        , rz = angle
        , solid =
            AlongX 0
                (Prism
                    { outline = wall -1 ++ List.reverse (wall 1)
                    , holes = []
                    , zMin = -cut.radius - 0.07
                    , height = 2 * cut.radius + 0.14
                    }
                )
        }


screwMeridian cfg =
    [ ( 0, cfg.zClamp )
    , ( cfg.rHead - 0.02, cfg.zClamp )
    , ( cfg.rHead, cfg.zClamp + 0.02 )
    , ( cfg.rHead, cfg.zTop - cfg.chamfer )
    , ( cfg.rHead - cfg.chamfer * 0.4, cfg.zTop - cfg.chamfer * 0.25 )
    , ( cfg.rHead - cfg.chamfer * 1.3, cfg.zTop )
    , ( 0, cfg.zTop )
    ]
