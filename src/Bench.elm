module Bench exposing (Msg(..), State, controls, initial, panel, phaseName, picker, sample, update)

import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick, onInput)
import Lever exposing (Phase(..))
import Picker
import Ui exposing (pressed)


type alias State =
    { beats : Float, playing : Bool, speed : Float, expanded : Bool, lens : String, labels : Bool, amplitude : Float }


initial =
    State 0.45 True 1 True "Full assembly" True (Lever.amplitude * 180 / pi)


type Msg
    = Tick Float
    | Play
    | Next
    | Scrub Float
    | Jump Float
    | Speed Float
    | Lens String
    | Labels
    | Timing Bool
    | Amplitude Float


phaseTimes =
    [ ( Free, "Free arc", 0.09 ), ( Unlock, "Unlock", 0.215 ), ( Impulse, "Impulse", 0.52 ), ( Drop, "Drop", 0.811 ), ( Locked, "Lock", 0.91 ) ]


phaseName s =
    phaseTimes |> List.filter (\( phase, _, _ ) -> phase == (sample s).phase) |> List.head |> Maybe.map (\( _, label, _ ) -> label) |> Maybe.withDefault ""


lenses =
    [ "Full assembly", "Balance complete", "Hairspring", "Roller jewel", "Pallet stones" ]


sample s =
    Lever.sample (degrees s.amplitude) s.beats


position s =
    let
        n =
            toFloat (floor s.beats)

        t =
            s.beats - n

        edge =
            acos (Lever.lift / (2 * degrees s.amplitude)) / pi
    in
    n
        + (if t < edge then
            t * 0.17 / edge

           else if t > 1 - edge then
            1 - (1 - t) * 0.17 / edge

           else
            0.17 + (t - edge) * 0.66 / (1 - 2 * edge)
          )


update event s =
    let
        arc =
            degrees s.amplitude

        n =
            toFloat (floor s.beats)

        at t =
            { s | playing = False, beats = Lever.studyTime arc t }
    in
    case event of
        Tick delta ->
            let
                elapsed =
                    Basics.min delta 100 * s.speed / 1000
            in
            { s
                | beats =
                    if s.expanded then
                        Lever.studyTime arc (position s + elapsed / 2.8)

                    else
                        s.beats + 6 * elapsed
            }

        Play ->
            { s | playing = not s.playing }

        Next ->
            phaseTimes |> List.map (\( _, _, v ) -> v) |> List.filter (\v -> v > position s - n + 0.0001) |> List.head |> Maybe.withDefault 1.09 |> (\v -> at (n + v))

        Scrub v ->
            at (2 * toFloat (floor (s.beats / 2)) + v)

        Jump v ->
            at (n + v)

        Speed v ->
            { s | speed = v }

        Timing expanded ->
            { s | expanded = expanded }

        Lens v ->
            { s | lens = v }

        Labels ->
            { s | labels = not s.labels }

        Amplitude v ->
            { s | amplitude = v }


angle v =
    let
        units =
            round (v * 1800 / pi)
    in
    (if units < 0 then
        "−"

     else
        ""
    )
        ++ String.fromInt (abs units // 10)
        ++ "."
        ++ String.fromInt (modBy 10 (abs units))
        ++ "°"


panel s =
    let
        current =
            sample s

        choice css label chosen msg =
            button [ classList [ ( css, True ), ( "chosen", chosen ) ], pressed chosen, onClick msg ] [ text label ]

        phase ( key, label, t ) =
            button [ classList [ ( "phase-step", True ), ( "chosen", current.phase == key ) ], onClick (Jump t) ] [ span [] [], text label ]

        spec name v =
            div [ class "spec" ] [ span [] [ text name ], strong [] [ text (angle v) ] ]

        explanation =
            case current.phase of
                Free ->
                    "The balance swings freely. One pallet stone holds the wheel while the roller jewel approaches the fork."

                Unlock ->
                    "The roller jewel turns the fork. The locked tooth recoils slightly before it clears the locking face."

                Impulse ->
                    "The tooth slides across the stone and drives the fork. The horns pass that impulse to the roller jewel."

                Drop ->
                    "The escape wheel advances freely until the opposite stone catches the next tooth."

                Locked ->
                    "The opposite pallet holds the wheel. One beat has advanced the 15-tooth wheel by half a tooth."
    in
    aside [ class "bench-panel" ]
        [ div [ class "list" ]
            [ div [ class "caption" ]
                [ text "FOCUS"
                , button [ class "label-switch", onClick Labels ]
                    [ text
                        (if s.labels then
                            "Hide labels"

                         else
                            "Show labels"
                        )
                    ]
                ]
            , div [ class "presets" ] (List.map (\name -> choice "lens-preset" name (name == s.lens) (Lens name)) lenses)
            , div [ class "caption" ] [ text "TIMING" ]
            , div [ class "segmented" ] [ choice "" "Lift study" s.expanded (Timing True), choice "" "3 Hz" (not s.expanded) (Timing False) ]
            , div [ class "phases" ] (List.map phase phaseTimes)
            , div [ class "desc" ] [ text explanation ]
            , p [ class "desc" ]
                [ text
                    (if s.lens == "Balance complete" then
                        "Flip to compare the spring and split collet with the double roller underneath. The stud and curb pins stay fixed while the staff turns."

                     else
                        "Kinematic study. The lift view slows the contact interval. Amplitude is prescribed, not measured."
                    )
                ]
            ]
        , div [ class "details" ] [ div [ class "caption" ] [ text "AMPLITUDE", span [] [ text (String.fromInt (round s.amplitude) ++ "°") ] ], input [ type_ "range", Html.Attributes.min "120", Html.Attributes.max "320", value (String.fromFloat s.amplitude), attribute "aria-label" "Amplitude", onInput (String.toFloat >> Maybe.withDefault initial.amplitude >> Amplitude) ] [], spec "Balance" current.balance, spec "Pallet fork" current.fork, spec "Wheel advance" (degrees (12 * (current.release - toFloat (floor s.beats)))) ]
        ]


picker s =
    Picker.view "Focus" Lens s.lens [ ( "", List.map (\name -> ( name, name )) lenses ) ]


controls s =
    Ui.transport { playing = s.playing, play = Play, step = Next, stepLabel = "Next phase", speed = s.speed, setSpeed = Speed }
        [ div [ class "scrubber" ] [ input [ type_ "range", attribute "aria-label" "Cycle", Html.Attributes.max "2000", value (String.fromInt (modBy 2000 (round (position s * 1000)))), onInput (String.toFloat >> Maybe.withDefault 0 >> (\v -> Scrub (v / 1000))) ] [] ] ]
