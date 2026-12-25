module Lever exposing (Phase(..), Sample, amplitude, atAngle, axis, held, lift, rollerRadius, sample, study, studyPoses, studyTime)

import Contact
import Workshop


polar =
    Workshop.polar Workshop.origin


tau =
    2 * pi


axis =
    atan2 (Tuple.second offset) (Tuple.first offset)


offset =
    Workshop.palletOffset Workshop.balance


distance =
    sqrt (Tuple.first offset ^ 2 + Tuple.second offset ^ 2)


amplitude =
    degrees 285


lift =
    degrees 44


bank =
    degrees 5


rollerRadius =
    distance * sin bank / sin (lift / 2 + bank)


reference =
    Contact.reference


pin angle =
    let
        ( x, y ) =
            polar rollerRadius angle
    in
    ( x - distance, y )


type Phase
    = Free
    | Unlock
    | Impulse
    | Drop
    | Locked


type alias Sample =
    { balance : Float, fork : Float, release : Float, stroke : Float, phase : Phase, side : Float, escape : Float }


advance =
    Contact.advance


strokeAt : Float -> Float -> Float
strokeAt side angle =
    let
        ( x, y ) =
            pin (clamp (-lift / 2) (lift / 2) angle)

        fork =
            atan2 -y -x
    in
    clamp 0 1 ((1 + side * fork / bank) / 2)


sample : Float -> Float -> Sample
sample arc beats =
    let
        count =
            floor beats

        part =
            beats - toFloat count

        side =
            if modBy 2 count == 0 then
                -1

            else
                1
    in
    atAngle count (side * arc * cos (pi * part))


atAngle : Int -> Float -> Sample
atAngle count angle =
    let
        side =
            if modBy 2 count == 0 then
                -1

            else
                1

        stroke =
            strokeAt side angle

        released =
            toFloat count + advance side stroke / 12

        phase =
            if stroke < 0.0000001 then
                Free

            else if stroke < 0.14 then
                Unlock

            else if stroke < 0.94 then
                Impulse

            else if stroke < 0.9999999 then
                Drop

            else
                Locked
    in
    { balance = angle
    , fork = side * bank * (2 * stroke - 1)
    , stroke = stroke
    , release = released
    , escape = reference - released * tau / 30
    , phase = phase
    , side = side
    }



-- Without power the balance still carries the fork, but the escape wheel waits
-- at its lock. The withdrawing stone only nudges it back by the draw.


held : Int -> Float -> Sample
held count angle =
    let
        free =
            atAngle count angle

        recoil =
            advance free.side (min 0.14 free.stroke)
    in
    { free | release = toFloat count, escape = reference - (toFloat count + recoil / 12) * tau / 30 }



-- Two beats in evenly weighted steps, as previewed and as checked for collisions.


studyPoses =
    48


study : Int -> Sample
study i =
    2 * toFloat i / studyPoses |> studyTime amplitude |> sample amplitude



-- Allocate most of the study timeline to the narrow lift interval; only the
-- time parameter changes. Both modes use precisely the same linkage.


studyTime arc cycles =
    let
        n =
            toFloat (floor cycles)

        t =
            cycles - n

        start =
            acos (lift / (2 * arc)) / pi

        mapFree x =
            start * (x / 0.17)
    in
    n
        + (if t < 0.17 then
            mapFree t

           else if t > 0.83 then
            1 - mapFree (1 - t)

           else
            start + (t - 0.17) * (1 - 2 * start) / 0.66
          )
