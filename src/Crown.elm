module Crown exposing (Action(..), Position(..), State, advance, align, initial, moving, panel, preview, readout, settle, synchronize, unlink, update)

import Click
import Clutch
import Format exposing (two)
import Gearing
import Html exposing (Html, button, div, span, text)
import Html.Attributes exposing (attribute, class, classList, disabled)
import Html.Events exposing (onClick)
import Mainspring
import Time


type Grip
    = Idle
    | Turning Float
    | Sliding Position Float


type Position
    = In
    | Time


type alias State =
    { position : Position
    , slide : Float
    , notch : Float
    , detents : Int
    , tooth : Int
    , grip : Grip
    , click : Click.State
    , turns : Float
    , lag : Float
    , pending : Float
    , offset : Float
    , epoch : Float
    , linked : Bool
    , flash : Float
    , bare : Bool
    }


type Action
    = Pull Position
    | Turn Float
    | Adjust Int
    | WindTurn
    | WindArbor
    | Drag Float Float
    | Release Bool
    | Reveal


initial : State
initial =
    State In 0 0 0 0 Idle Click.initial 0 0 0 0 0 True 0 False



-- The winding pinion drives the crown wheel, which reverses into the ratchet.


reservePerTurn =
    Mainspring.secondsPerTurn * Click.teethPerTurn / toFloat Gearing.winding.input.n



-- The two idlers cancel; the clutch has 11 face teeth.


minutesPerTurn =
    60 * Clutch.wolfTeeth / toFloat Gearing.cannon.output.n



-- The nominal CAD pose is 10:09:00. Synchronise the hands, not the train.


reference =
    10 * 3600 + 9 * 60


synchronize zone now elapsed state =
    let
        civil =
            Time.toHour zone now * 3600 + Time.toMinute zone now * 60 + Time.toSecond zone now

        subsecond =
            toFloat (Time.toMillis zone now * 6 // 1000) / 6
    in
    { state | epoch = toFloat (modBy 43200 civil - reference) + subsecond - elapsed }


unlink state =
    { state | linked = False }


readout elapsed state =
    let
        base =
            toFloat reference + state.epoch + elapsed + 1.0e-7

        whole =
            modBy 43200 (floor (base + state.offset))

        h =
            modBy 12 (whole // 3600)
    in
    two
        (if h == 0 then
            12

         else
            h
        )
        ++ ":"
        ++ two (modBy 60 (whole // 60))
        ++ ":"
        ++ two (modBy 60 (floor base))


travel position =
    case position of
        In ->
            0

        Time ->
            1


settle s =
    { s | click = Click.settle s.click }



-- Pick a gap before engaging. Hold its index as the train advances during setting.


align elapsed s =
    if s.slide == 0 && s.position == In then
        let
            phase =
                (elapsed + s.epoch + s.offset) * toFloat Gearing.cannon.output.n / 3600
        in
        { s | tooth = round (phase - Clutch.wolfTeeth * s.turns) }

    else
        s


target s =
    case s.grip of
        Sliding _ goal ->
            goal

        _ ->
            travel s.position


moving s =
    Click.moving s.click || s.flash > 0 || s.slide /= target s


advance dt s =
    let
        goal =
            target s

        -- The lever climbs the scallop slowly, then snaps down the far side.
        downhill =
            if goal > s.slide then
                s.slide >= 0.54

            else
                s.slide <= 0.54

        step =
            dt
                * (if downhill then
                    10

                   else
                    4.6
                  )

        slide =
            if abs (goal - s.slide) <= step then
                goal

            else
                s.slide + clamp -step step (goal - s.slide)

        -- A half-pull that springs back stays in its notch and is silent.
        landed =
            (slide == 0 || slide == 1) && slide /= s.notch
    in
    { s
        | click =
            case s.grip of
                Turning _ ->
                    Click.follow dt s.click

                _ ->
                    Click.advance dt s.click
        , slide = slide
        , notch =
            if landed then
                slide

            else
                s.notch
        , detents =
            if landed then
                s.detents + 1

            else
                s.detents
        , flash = max 0 (s.flash - 3 * dt)
    }



-- Button presses commit immediately; only the visible motion is eased.


preview s reserve =
    let
        remaining =
            s.pending * s.flash * s.flash * (3 - 2 * s.flash)

        winding =
            (s.click.input - s.click.shown) / Click.teethPerTurn

        shown =
            { s | turns = s.turns - remaining - (s.click.input - s.click.travel) / Click.teethPerTurn, offset = s.offset - remaining * minutesPerTurn * 60 }
    in
    ( shown, max 0 (reserve - winding * reservePerTurn) )


toggle s =
    if s.position == In then
        Time

    else
        In



-- Lock a stroke to its first deliberate direction, relative to the projected stem.


drag reserve along across s =
    let
        turn previous =
            let
                ( next, amount ) =
                    update reserve (Turn ((across - previous) / 90)) s
            in
            ( { next | grip = Turning across }, amount )

        slide start =
            let
                goal =
                    clamp 0 1 (travel start + along / 36)

                position =
                    if goal > 0.63 then
                        Time

                    else if goal < 0.37 then
                        In

                    else
                        s.position

                shown =
                    if position == start then
                        goal

                    else
                        travel position
            in
            ( { s
                | click = Click.settle s.click
                , grip = Sliding start shown
                , position = position
                , flash =
                    if position /= s.position then
                        1

                    else
                        s.flash
              }
            , reserve
            )
    in
    case s.grip of
        Turning previous ->
            turn previous

        Sliding start _ ->
            slide start

        Idle ->
            if abs along >= 8 && abs along >= 1.35 * abs across then
                slide s.position

            else if abs across >= 8 then
                turn 0

            else
                ( s, reserve )


update : Float -> Action -> State -> ( State, Float )
update reserve action s =
    case action of
        Drag along across ->
            drag reserve along across { s | pending = 0 }

        Release tap ->
            if tap && s.grip == Idle then
                update reserve (Pull (toggle s)) s

            else
                case s.grip of
                    Turning _ ->
                        let
                            unwound =
                                (s.click.input - s.click.shown) / Click.teethPerTurn
                        in
                        ( { s | grip = Idle, click = Click.cancel s.click, turns = s.turns - unwound }, max 0 (reserve - unwound * reservePerTurn) )

                    _ ->
                        ( { s | grip = Idle }, reserve )

        Pull position ->
            ( settle { s | grip = Idle, position = position, flash = 1, pending = 0 }, reserve )

        WindArbor ->
            wind reserve (Mainspring.secondsPerTurn / reservePerTurn) s

        WindTurn ->
            if s.position == In then
                update reserve (Turn 1) s

            else
                ( s, reserve )

        Adjust minutes ->
            if s.position == Time then
                animateTurn reserve (toFloat minutes / minutesPerTurn) s

            else
                ( s, reserve )

        Turn turns ->
            case s.position of
                In ->
                    wind reserve turns s

                Time ->
                    ( { s | turns = s.turns + turns, offset = s.offset + turns * minutesPerTurn * 60, flash = 1, pending = 0 }, reserve )

        Reveal ->
            ( { s | bare = not s.bare }, reserve )


wind reserve turns s =
    let
        -- Turned back, the clutch slips over the pinion. Turned forward again,
        -- it first closes the gap to the next steep flank.
        gap =
            s.lag - toFloat (floor s.lag)

        idle =
            clamp 0 (gap / Clutch.teeth) turns

        lag =
            if turns < 0 then
                s.lag - turns * Clutch.teeth

            else if idle * Clutch.teeth >= gap then
                toFloat (floor s.lag)

            else
                s.lag - idle * Clutch.teeth

        accepted =
            clamp 0 (max 0 ((Mainspring.capacity - reserve) / reservePerTurn)) (turns - idle)
    in
    ( { s | click = Click.stroke accepted s.click, lag = lag, turns = s.turns + min 0 turns + idle + accepted, flash = 1, pending = 0 }, min Mainspring.capacity (reserve + accepted * reservePerTurn) )


animateTurn reserve turns s =
    let
        ( before, _ ) =
            preview s reserve

        ( next, amount ) =
            update reserve (Turn turns) s
    in
    ( { next | pending = (next.offset - before.offset) / (minutesPerTurn * 60) }, amount )


panel elapsed reserve showWorks s =
    let
        detent pos name =
            button
                [ classList [ ( "chosen", pos == s.position ) ]
                , attribute "aria-pressed"
                    (if pos == s.position then
                        "true"

                     else
                        "false"
                    )
                , onClick (Pull pos)
                ]
                [ text name ]

        adjust n name =
            button [ class "outline", onClick (Adjust n) ] [ text name ]

        full =
            Mainspring.capacity - reserve < 1
    in
    div [ class "keyless" ]
        [ div [ class "spec" ]
            [ span [] [ text (readout elapsed s) ]
            , Html.strong []
                [ text
                    (if full then
                        "Full wind"

                     else
                        Format.hours reserve
                    )
                ]
            ]
        , div [ class "segmented" ] [ detent In "In · Wind", detent Time "1 · Set time" ]
        , div [ class "actions adjust" ]
            (case s.position of
                In ->
                    [ button [ class "outline", disabled full, onClick WindTurn ] [ text "Wind one turn" ], button [ class "outline", onClick (Pull Time) ] [ text "Pull out" ] ]

                Time ->
                    [ adjust -60 "−1 h", adjust -1 "−1 m", adjust 1 "+1 m", adjust 60 "+1 h" ]
            )
        , div [ class "desc crown-help" ]
            [ text
                (if s.position == Time then
                    "Drag up or down to set the hands. Push in to wind. Setting does not stop the seconds."

                 else
                    "Drag up on the crown to wind. Pull outward or tap to set the time."
                )
            ]
        , if showWorks then
            div [ class "actions" ]
                [ button [ class "outline", onClick Reveal ]
                    [ text
                        (if s.bare then
                            "Refit jumper"

                         else
                            "Reveal yoke"
                        )
                    ]
                ]

          else
            text ""
        ]
