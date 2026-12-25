module Balance exposing (State, advance, initial, moving, sample, target)

import Lever
import Mainspring


{-| While held, the escape wheel waits at lock number `beats` and `drift` is how
far the free swing has moved on from it, in beats.
-}
type alias State =
    { beats : Float, arc : Float, drift : Float, held : Bool }


target : Float -> Float
target reserve =
    Lever.amplitude * sqrt (Mainspring.driveFactor reserve)


initial : Float -> State
initial reserve =
    State 0.5 (target reserve) 0 False


moving : Float -> State -> Bool
moving reserve state =
    reserve > 0 || state.arc > 0


sample : State -> Lever.Sample
sample state =
    if state.held then
        Lever.held (round state.beats) (-state.arc * cos (pi * (state.beats + state.drift)))

    else
        Lever.sample (working state) state.beats



-- A powered swing always carries the fork right across.


working state =
    max (Lever.lift / 2) state.arc


build seconds goal arc =
    goal + (arc - goal) * e ^ (-1.65 * seconds)


advance : Float -> Float -> State -> ( State, Float )
advance seconds reserve state =
    if state.held then
        if reserve > 0 then
            restart seconds reserve state

        else
            ( coast seconds state, 0 )

    else
        let
            driven =
                min reserve seconds

            next =
                { state
                    | beats = state.beats + 6 * driven
                    , arc = build driven (target (reserve - driven / 2)) state.arc
                }
        in
        if reserve > seconds then
            ( next, reserve - driven )

        else
            ( release (seconds - driven) next, 0 )



-- The swing in progress finishes its impulse, a few milliseconds at most, and
-- leaves the wheel locked.


release seconds state =
    let
        count =
            toFloat (floor state.beats)

        part =
            state.beats - count

        window =
            asin (Lever.lift / 2 / working state) / pi

        finish =
            (0.5 + window - part) / 6
    in
    if part <= 0.5 - window then
        coast seconds { state | beats = count, drift = part, held = True }

    else if finish > seconds then
        { state | beats = state.beats + 6 * seconds }

    else
        coast (seconds - max 0 finish) { state | beats = count + 1, drift = max part (0.5 + window) - 1, held = True }


swing seconds state =
    let
        phase =
            state.drift + 6 * seconds
    in
    phase - 2 * toFloat (round (phase / 2))


coast seconds state =
    let
        arc =
            state.arc * e ^ (-2.4 * seconds)
    in
    if arc < degrees 0.35 then
        -- At rest the roller jewel holds the fork midway between its banks.
        { state | arc = 0, drift = -0.5 }

    else
        { state | arc = arc, drift = swing seconds state }



-- The wheel is picked up again only when the balance returns to the side it was
-- locked on, with enough swing to carry the fork across.


restart seconds reserve state =
    let
        wait =
            (if state.drift < -1.0e-9 then
                -state.drift

             else
                2 - state.drift
            )
                / 6

        goal =
            target reserve
    in
    if seconds < wait then
        ( { state | arc = build seconds goal state.arc, drift = swing seconds state }, reserve )

    else
        let
            arc =
                build wait goal state.arc
        in
        advance (seconds - wait) reserve { state | arc = arc, drift = 0, held = arc < 0.8 * Lever.lift }
