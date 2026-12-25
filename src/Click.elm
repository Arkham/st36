module Click exposing (State, advance, cancel, drive, follow, initial, lift, moving, overtravel, pitch, release, settle, stroke, teethPerTurn)

import Array
import Gearing


type alias State =
    { input : Float, shown : Float, travel : Float, landed : Int, strikes : Int, hold : Float }


initial =
    State 0 0 0 0 0 0


teethPerTurn =
    13


pitch =
    2 * pi / toFloat Gearing.winding.input.n



-- A recoil click: the beak rolls up through the gap like a one-leaf pinion,
-- then chatters. Released, the ratchet drags it back down the same path.


release =
    85 / 32


overtravel =
    release - 1


samples =
    Array.fromList
        [ 0.0, 0.1, 0.15, 0.25, 0.75, 1.7, 2.6, 3.45, 4.3, 5.15, 6.0, 6.8, 7.65, 8.45, 9.25, 10.05, 10.85, 11.6, 12.4, 13.15, 13.95, 14.7, 15.5, 16.25, 17.0, 17.8, 18.55, 19.3, 20.1, 20.85, 21.6, 22.35, 23.15, 23.9, 24.65, 25.45, 26.25, 27.0, 27.8, 28.55, 29.3, 30.05, 30.85, 31.6, 32.3, 33.05, 33.8, 34.55, 35.25, 35.95, 36.65, 37.35, 38.05, 38.7, 39.35, 40.0, 40.6, 41.25, 41.85, 42.5, 43.1, 43.65, 44.25, 44.75, 45.3, 45.85, 46.4, 46.9, 47.35, 47.8, 48.2, 48.65, 49.05, 49.35, 49.65, 49.95, 50.2, 50.35, 50.45, 50.55, 50.5, 50.35, 50.15, 49.45, 47.35 ]


lift phase =
    let
        x =
            clamp 0 (toFloat (Array.length samples - 1)) (phase * 32)

        i =
            min (Array.length samples - 2) (floor x)

        at n =
            Maybe.withDefault 0 (Array.get n samples)
    in
    degrees (at i + (at (i + 1) - at i) * (x - toFloat i))


stroke turns s =
    if turns > 0 then
        { s | input = s.input + turns * teethPerTurn, hold = 0.16 }

    else
        s


moving s =
    s.shown < s.input || s.hold > 0 || s.travel /= toFloat s.landed


settle s =
    let
        landed =
            floor (s.input + 1.0e-8)
    in
    { s | shown = s.input, travel = toFloat landed, landed = landed, hold = 0 }



-- Teeth still queued when the crown is let go never turn.


cancel s =
    { s | input = s.shown, hold = 0 }


advance =
    turnAt 18



-- A dragged crown stays under the finger however fast it moves.


follow dt s =
    turnAt (max 18 (30 * (s.input - s.shown))) dt s


turnAt rate dt s =
    let
        -- Spread batched wheel and button input across visible tooth releases.
        target =
            s.input + overtravel

        driven =
            min target (s.travel + rate * dt)

        shown =
            if driven == target then
                s.input

            else
                max s.shown (driven - overtravel)

        landed =
            floor (shown + 1.0e-8)

        remaining =
            max 0 (dt - (target - s.travel) / rate)

        hold =
            max 0 (s.hold - remaining)

        travel =
            if s.hold == 0 then
                max (toFloat s.landed) (s.travel - 24 * dt)

            else
                max (toFloat landed) (driven - 24 * max 0 (remaining - s.hold))
    in
    { s | shown = shown, travel = travel, landed = landed, strikes = s.strikes + landed - s.landed, hold = hold }


drive s =
    lift (s.travel - toFloat s.landed)
