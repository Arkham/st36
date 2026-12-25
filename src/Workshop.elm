module Workshop exposing (..)

import Cad exposing (Solid(..), raise)
import Machining


type alias Point =
    ( Float, Float )


type alias Part =
    { id : String, name : String, solid : Solid }


part =
    Part


origin =
    ( 0, 0 )



-- ST3600 key drawing. Dial side is viewed along +Z, with the stem at three.


bodyRadius =
    36.6 / 2


flangeRadius =
    37.2 / 2


dialSeat =
    -1.05



-- The stem lies in an open channel, closed from above by the barrel bridge.


stemJournal =
    0.695


stemChannel =
    stemJournal + 0.025



-- Heights from the ST3600 drawing, with the dial seat at -1.05: the plate is
-- 2.25 mm thick, the bridges reach 4.20 and the stem runs at 1.85. Bridge work
-- and the escapement are drawn about their own datums, then set to these levels.


plateTop =
    1.2


deckLevel =
    -1.4


escapementLevel =
    -0.62


balanceLevel =
    -1.05


level dz item =
    { item | solid = raise dz item.solid }


stemHeight =
    dialSeat + 1.85



-- The round pilot runs through the web between the recess and pinion window.


stemPilot =
    { tip = 8.54, radius = 0.245, square = 11.05 }


hourFit =
    2 / 2


minuteFit =
    1.15 / 2


cannonLand =
    0.37


secondsFit =
    0.27 / 2


dialFeet =
    [ ( 9.73, -12.3 ), ( -11.62, 10.25 ) ]


caseHoles =
    [ ( 12.624, -12.043 ), ( -11.2, 13.404 ) ]


barrel =
    ( 4.55, 8.36 )


crown =
    ( 11.53, 0.04 )


third =
    ( -6.32, 2.4 )



-- Dimensioned at 10.25 mm on the ST3600 drawing.


fourth =
    ( -10.25, 0 )


escape =
    ( -10.69, -4.4 )


pallet =
    ( -8, -6.81 )


balance =
    ( -4.3, -10.14 )


palletOffset ( x, y ) =
    ( x - Tuple.first pallet, y - Tuple.second pallet )


minute =
    ( 2.49, -4.49 )


setting =
    ( 10.03, 0 )


settingPostRadius =
    0.67


intermediate =
    ( 7.69, -2.49 )



-- The beak points down into the teeth when the mainspring holds the ratchet.


clickRest =
    degrees -48.75


ratchetRest =
    degrees -5.930305


click =
    ( -2.75, 12.55 )


add ( a, b ) ( x, y ) =
    ( x + a, y + b )


polar p r angle =
    add p ( r * cos angle, r * sin angle )


rotate a ( x, y ) =
    ( x * cos a - y * sin a, x * sin a + y * cos a )


series n fn =
    List.map (toFloat >> fn) (List.range 0 (n - 1))


arc p r a b n =
    series (n + 1) (\i -> polar p r (degrees (a + (b - a) * i / toFloat n)))


circular r first last n =
    let
        step =
            degrees (last - first) / toFloat n

        handle =
            4 / 3 * r * tan (step / 4)

        span i =
            let
                a =
                    degrees first + i * step

                end =
                    a + step
            in
            [ rotate a ( r, 0 ), rotate a ( r, handle ), rotate end ( r, -handle ) ]
    in
    series n span ++ [ [ rotate (degrees last) ( r, 0 ) ] ]


circle p r =
    List.take 48 (arc p r 0 360 48)


box ( x, y ) w h =
    [ ( x - w / 2, y - h / 2 ), ( x + w / 2, y - h / 2 ), ( x + w / 2, y + h / 2 ), ( x - w / 2, y + h / 2 ) ]


slot ( x, y ) w h =
    arc ( x, y + (h - w) / 2 ) (w / 2) 0 180 12 ++ arc ( x, y - (h - w) / 2 ) (w / 2) 180 360 12


plate z h outline holes =
    Prism { outline = outline, holes = holes, zMin = z, height = h }



-- Each segment starts at its first pole and ends at the next segment's start.


profile z h bevel outline holes bores =
    Profile { loops = outline :: holes, bores = bores, zMin = z, height = h, bevel = bevel }


mapPath f =
    List.map (List.map f)


ring ( x, y ) z h radius bore =
    Cylinder { x = x, y = y, zMin = z, height = h, radius = radius, bore = bore }


disc p z h r =
    ring p z h r 0


place ( x, y ) z a solid =
    Transform { x = x, y = y, z = z, rz = a, solid = solid }


screwAngle p =
    degrees (toFloat (modBy 173 (round (Tuple.first p * 93 + Tuple.second p * 151))))



-- A negative lead cuts a left-hand thread.


type alias Form =
    { radius : Float, head : Float, length : Float, shank : Float, point : Float, lead : Float }


threaded { head, length, shank, point, lead } =
    let
        run =
            length - head - point

        turns =
            round (run / abs lead)

        pitch =
            run / toFloat turns
    in
    { pitch =
        if lead < 0 then
            -pitch

        else
            pitch
    , turns = turns
    , major = shank
    , minor = shank - 0.52 * pitch
    , zMin = point - length
    }


screw form id name p z =
    let
        t =
            threaded form

        head =
            Revolve { x = 0, y = 0, z = 0, profile = Machining.screwMeridian { rHead = form.radius, zClamp = -form.head, zTop = 0, chamfer = 0.045 } }

        tip =
            if form.point > 0 then
                [ cone (t.minor + 0.01) t.zMin form.point ]

            else
                []

        notch =
            Machining.driverSlot origin 0 { radius = form.radius, width = clamp 0.16 0.3 (form.radius * 0.22), face = 0, floor = -(max 0.16 (form.head * 0.32)) }
    in
    part id name (place p z (screwAngle p) (Cut (Fuse (head :: Thread t :: tip)) [ notch ]))


cone r z length =
    Revolve { x = 0, y = 0, z = z, profile = [ ( 0, -length ), ( r, 0 ), ( r, 0.02 ), ( 0, 0.02 ) ] }


ruby =
    Paint 0x00AA1856


gold =
    Paint 0x00E8B85C


steel =
    Paint 0x00B9C0C8


pivotSteel =
    Paint 0x00DDE5EE



-- A small rolled edge leaves a flat land on the burnished end.


pivotEnd z radius =
    let
        edge =
            min 0.032 (radius * 0.22)
    in
    ( 0, z ) :: arc ( radius - edge, z + edge ) edge -90 0 4


arborBetween ( x, y ) ( lo, lowerRadius ) middle ( hi, upperRadius ) =
    let
        top =
            pivotEnd -hi upperRadius |> List.reverse |> List.map (\( r, z ) -> ( r, -z ))
    in
    pivotSteel (Revolve { x = x, y = y, z = 0, profile = pivotEnd lo lowerRadius ++ middle ++ top })



-- Straight watch pivots with a quarter-circle congé at each shoulder.


escapementStaff radius foot shoulder middle ( low, high ) =
    let
        fillet =
            0.03

        root =
            radius + fillet

        bottom =
            arc ( root, foot ) fillet 180 90 6

        top =
            arc ( root, shoulder + fillet ) fillet -90 -180 6
    in
    arborBetween origin ( low, radius ) (bottom ++ middle ++ top) ( high, radius )


pivotBore p =
    if p == pallet then
        0.094

    else if p == escape then
        0.07

    else
        0.14



-- The oil cup faces out of the movement: up on a bridge, down in the plate.


jewel p z r bore =
    ruby (Revolve { x = Tuple.first p, y = Tuple.second p, z = z, profile = jewelSection r bore })


plateJewel p z r bore =
    ruby (Revolve { x = Tuple.first p, y = Tuple.second p, z = z, profile = List.map (\( x, h ) -> ( x, 0.39 - h )) (jewelSection r bore) })


jewelSection r bore =
    [ ( bore, 0 ), ( r * 0.86, 0 ), ( r, 0.06 ), ( r, 0.33 ), ( r * 0.86, 0.39 ), ( r * 0.68, 0.39 ), ( bore * 1.35, 0.26 ), ( bore, 0.25 ) ]
