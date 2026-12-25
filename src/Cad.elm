module Cad exposing (Solid(..), encodeSolid, raise)

import Json.Encode as E


type alias BeveledProfile =
    { outline : List (List ( Float, Float )), zMin : Float, height : Float, bevel : Float }


type Solid
    = Prism
        { outline : List ( Float, Float )
        , holes : List (List ( Float, Float ))
        , zMin : Float
        , height : Float
        }
    | Profile { loops : List (List (List ( Float, Float ))), bores : List ( ( Float, Float ), Float ), zMin : Float, height : Float, bevel : Float }
    | Wire { segments : List (List ( Float, Float, Float )), radius : Float }
    | Anglage BeveledProfile
    | Aperture BeveledProfile
    | Cylinder
        { x : Float
        , y : Float
        , zMin : Float
        , radius : Float
        , height : Float
        , bore : Float
        }
    | Revolve
        { profile : List ( Float, Float )
        , x : Float
        , y : Float
        , z : Float
        }
    | Ribbon { outer : List ( Float, Float ), inner : List ( Float, Float ), zMin : Float, height : Float }
    | Thread { minor : Float, major : Float, pitch : Float, turns : Int, zMin : Float }
    | AlongX Float Solid
    | TurnedX { profile : List ( Float, Float ), z : Float }
    | Fuse (List Solid)
    | Cut Solid (List Solid)
    | Transform
        { x : Float
        , y : Float
        , z : Float
        , rz : Float
        , solid : Solid
        }
    | Paint Int Solid



-- Move a solid along the assembly axis without changing how it is built.


raise : Float -> Solid -> Solid
raise dz solid =
    case solid of
        Prism p ->
            Prism { p | zMin = p.zMin + dz }

        Profile p ->
            Profile { p | zMin = p.zMin + dz }

        Wire w ->
            Wire { w | segments = List.map (List.map (\( x, y, z ) -> ( x, y, z + dz ))) w.segments }

        Anglage p ->
            Anglage { p | zMin = p.zMin + dz }

        Aperture p ->
            Aperture { p | zMin = p.zMin + dz }

        Cylinder c ->
            Cylinder { c | zMin = c.zMin + dz }

        Revolve r ->
            Revolve { r | z = r.z + dz }

        Ribbon r ->
            Ribbon { r | zMin = r.zMin + dz }

        Thread t ->
            Thread { t | zMin = t.zMin + dz }

        AlongX z inner ->
            AlongX (z + dz) inner

        TurnedX t ->
            TurnedX { t | z = t.z + dz }

        Fuse items ->
            Fuse (List.map (raise dz) items)

        Cut base tools ->
            Cut (raise dz base) (List.map (raise dz) tools)

        Transform t ->
            Transform { t | z = t.z + dz }

        Paint color inner ->
            Paint color (raise dz inner)


encodePoint2 : ( Float, Float ) -> E.Value
encodePoint2 ( x, y ) =
    E.list E.float [ x, y ]


encodeBeveled op p =
    E.object [ ( "op", E.string op ), ( "zMin", E.float p.zMin ), ( "height", E.float p.height ), ( "bevel", E.float p.bevel ), ( "outline", E.list (E.list encodePoint2) p.outline ) ]


encodeSolid : Solid -> E.Value
encodeSolid solid =
    case solid of
        Prism p ->
            E.object
                [ ( "op", E.string "prism" )
                , ( "outline", E.list encodePoint2 p.outline )
                , ( "holes", E.list (E.list encodePoint2) p.holes )
                , ( "zMin", E.float p.zMin )
                , ( "height", E.float p.height )
                ]

        Profile p ->
            E.object [ ( "op", E.string "profile" ), ( "zMin", E.float p.zMin ), ( "height", E.float p.height ), ( "bevel", E.float p.bevel ), ( "loops", E.list (E.list (E.list encodePoint2)) p.loops ), ( "bores", E.list (\( q, r ) -> E.list identity [ encodePoint2 q, E.float r ]) p.bores ) ]

        Wire w ->
            E.object [ ( "op", E.string "wire" ), ( "segments", E.list (E.list (\( x, y, z ) -> E.list E.float [ x, y, z ])) w.segments ), ( "radius", E.float w.radius ) ]

        Anglage p ->
            encodeBeveled "anglage" p

        Aperture p ->
            encodeBeveled "aperture" p

        Cylinder c ->
            E.object
                [ ( "op", E.string "cylinder" )
                , ( "x", E.float c.x )
                , ( "y", E.float c.y )
                , ( "zMin", E.float c.zMin )
                , ( "radius", E.float c.radius )
                , ( "height", E.float c.height )
                , ( "bore", E.float c.bore )
                ]

        Revolve r ->
            E.object
                [ ( "op", E.string "revolve" )
                , ( "profile", E.list encodePoint2 r.profile )
                , ( "x", E.float r.x )
                , ( "y", E.float r.y )
                , ( "z", E.float r.z )
                ]

        Ribbon r ->
            E.object [ ( "op", E.string "ribbon" ), ( "outer", E.list encodePoint2 r.outer ), ( "inner", E.list encodePoint2 r.inner ), ( "zMin", E.float r.zMin ), ( "height", E.float r.height ) ]

        Thread t ->
            E.object [ ( "op", E.string "thread" ), ( "minor", E.float t.minor ), ( "major", E.float t.major ), ( "pitch", E.float t.pitch ), ( "turns", E.int t.turns ), ( "zMin", E.float t.zMin ) ]

        AlongX z section ->
            E.object [ ( "op", E.string "along-x" ), ( "z", E.float z ), ( "solid", encodeSolid section ) ]

        TurnedX r ->
            E.object
                [ ( "op", E.string "revolve" )
                , ( "axis", E.string "x" )
                , ( "profile", E.list encodePoint2 r.profile )
                , ( "x", E.float 0 )
                , ( "y", E.float 0 )
                , ( "z", E.float r.z )
                ]

        Fuse items ->
            E.object
                [ ( "op", E.string "fuse" )
                , ( "items", E.list encodeSolid items )
                ]

        Cut base tools ->
            E.object
                [ ( "op", E.string "cut" )
                , ( "base", encodeSolid base )
                , ( "tools", E.list encodeSolid tools )
                ]

        Transform t ->
            E.object
                [ ( "op", E.string "transform" )
                , ( "x", E.float t.x )
                , ( "y", E.float t.y )
                , ( "z", E.float t.z )
                , ( "rz", E.float t.rz )
                , ( "solid", encodeSolid t.solid )
                ]

        Paint color inner ->
            E.object
                [ ( "op", E.string "paint" )
                , ( "color", E.int color )
                , ( "solid", encodeSolid inner )
                ]
