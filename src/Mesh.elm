module Mesh exposing (Frame, Msg(..), State, frame, initial, overlay, panel, picker, scrubber, update)

import Cycloid
import Gearing as G
import Html exposing (Html, button, div, span, text)
import Html.Attributes as A exposing (class, title)
import Html.Events exposing (onClick, onInput)
import Picker
import Svg
import Svg.Attributes as S


type alias Study =
    { name : String, left : String, right : String, pair : G.Pair }


studies =
    [ Study "Barrel → centre" "Barrel" "Centre pinion" G.barrel
    , Study "Centre → third" "Centre wheel" "Third pinion" G.centre
    , Study "Third → fourth" "Third wheel" "Fourth pinion" G.third
    , escapeStudy
    , Study "Cannon → minute" "Cannon pinion" "Minute wheel" (G.Pair G.cannon.output G.cannon.input)
    , Study "Minute → hour" "Minute pinion" "Hour wheel" (G.Pair G.hour.output G.hour.input)
    , Study "Minute → idler" "Minute wheel" "Intermediate wheel" G.idler
    , Study "Idler → setting" "Intermediate wheel" "Setting wheel" G.setting
    , Study "Crown → ratchet" "Crown wheel" "Ratchet" (G.Pair G.winding.output G.winding.input)
    ]


escapeStudy =
    Study "Fourth → escape" "Fourth wheel" "Escape pinion" G.fourth


type alias State =
    { study : Study, cycles : Float, fit : Bool, guides : Bool, playing : Bool, tilted : Bool, zoom : Float, width : Float, height : Float }


type alias Gear =
    { x : Float, y : Float, r : Float, n : Int, id : String }


type alias Frame =
    { a : Gear, b : Gear, fit : Bool, guides : Bool, cycles : Float, unit : Float, x : Float, y : Float, tilt : Float }


frame s =
    let
        gear g =
            Gear (Tuple.first g.center) (Tuple.second g.center) g.r g.n g.id

        size =
            layout s

        input =
            s.study.pair.input

        output =
            s.study.pair.output

        line =
            atan2 (Tuple.second output.center - Tuple.second input.center) (Tuple.first output.center - Tuple.first input.center)

        phase =
            (line - input.angle) * toFloat input.n / (2 * pi)
    in
    Frame (gear input) (gear output) s.fit s.guides (s.cycles + phase - toFloat (round phase) - (pi / 4 - 0.022) / pi) size.unit (size.x - s.width / 2) (s.height / 2 - size.y) size.tilt


type Msg
    = Choose Study
    | ToggleGuides
    | Fit
    | Tilt
    | Resize { width : Float, height : Float }
    | Zoom Float
    | Reset
    | Scrub String
    | Tick Float
    | Next
    | Play
    | Drag Float


initial =
    State escapeStudy 0 False True True True 1 900 700


fraction s =
    s.cycles - toFloat (floor s.cycles)


update event state =
    case event of
        Choose study ->
            { state | study = study, cycles = 0 }

        ToggleGuides ->
            { state | guides = not state.guides }

        Fit ->
            { state | fit = not state.fit, zoom = 1 }

        Tilt ->
            { state | tilted = not state.tilted }

        Resize v ->
            { state | width = v.width, height = v.height }

        Zoom k ->
            { state | zoom = clamp 0.45 5 (state.zoom * k) }

        Reset ->
            { state | fit = False, zoom = 1, tilted = True, cycles = 0 }

        Scrub raw ->
            { state | cycles = toFloat (floor state.cycles) + Maybe.withDefault 0 (String.toFloat raw) / 1000, playing = False }

        Tick delta ->
            { state | cycles = state.cycles + delta * 0.0005 }

        Next ->
            { state | cycles = state.cycles + 1 / 12, playing = False }

        Play ->
            { state | playing = not state.playing }

        Drag delta ->
            { state | cycles = state.cycles + delta / 160, playing = False }


layout state =
    let
        pair =
            state.study.pair

        a =
            toFloat pair.input.n / 2

        b =
            toFloat pair.output.n / 2

        w =
            state.width

        h =
            state.height

        available =
            max 150
                (h
                    - (if w < 600 then
                        213

                       else
                        200
                      )
                )

        unit =
            state.zoom
                * (if state.fit then
                    min ((w - 68) / (2 * (a + b) + 4)) (available / (2 * max a b + 3))

                   else
                    min (w / 21) (available / 13.4)
                  )

        origin =
            if state.fit then
                (a - b) * unit

            else
                clamp -1.1 1.1 ((a - b) / 5) * unit

        tilt =
            if state.tilted then
                -0.32

            else
                0
    in
    { unit = unit
    , tilt = tilt
    , x = w / 2 + origin
    , y =
        h
            / 2
            - (if w < 600 then
                41

               else
                16
              )
    , left = a
    , right = b
    }



-- In pitch coordinates the contact locus is a pair of rolling-circle arcs.


contact roller travel =
    let
        a =
            travel / roller
    in
    ( roller
        * (1 - cos a)
        * (if travel < 0 then
            -1

           else
            1
          )
    , roller * sin a
    )


overlay state =
    let
        s =
            layout state

        pair =
            state.study.pair

        d =
            Cycloid.dimensions pair.input.cut pair.output.cut

        mate =
            Cycloid.dimensions pair.output.cut pair.input.cut

        str =
            String.fromFloat

        toX x =
            str (s.x + x * s.unit)

        toY y =
            str (s.y - y * s.unit * cos s.tilt)

        locus t =
            contact
                (if t < 0 then
                    mate.roller

                 else
                    d.roller
                )
                t

        point t =
            let
                ( x, y ) =
                    locus t
            in
            toX x ++ "," ++ toY y

        path =
            String.join " " (List.map (\i -> point (-mate.roll + toFloat i / 60 * (d.roll + mate.roll))) (List.range 0 60))

        dot t =
            let
                ( x, y ) =
                    locus t
            in
            Svg.circle [ S.cx (toX x), S.cy (toY y), S.r "5", S.fill "#7affdb", S.stroke "#143a34", S.strokeWidth "2" ] []

        ringAt x r =
            Svg.ellipse
                [ S.cx (toX x)
                , S.cy (toY 0)
                , S.rx (str (s.unit * r))
                , S.ry (str (s.unit * r * cos s.tilt))
                , S.fill "none"
                , S.stroke "#f5f8ff"
                , S.strokeDasharray "6 5"
                , S.strokeWidth "1.25"
                , S.opacity "0.88"
                ]
                []

        contacts =
            List.map (\t -> (fraction state + t) * pi) [ -1, 0 ] |> List.filter (\t -> t >= -mate.roll && t <= d.roll) |> List.map dot
    in
    if not state.guides then
        text ""

    else
        div [ class "mesh-lines" ]
            [ Svg.svg [ S.class "trace", S.viewBox ("0 0 " ++ str state.width ++ " " ++ str state.height) ]
                ([ ringAt -s.left s.left
                 , ringAt s.right s.right
                 , Svg.circle [ S.cx (toX 0), S.cy (toY 0), S.r "3", S.fill "#fff" ] []
                 ]
                    ++ (Svg.polyline [ S.points path, S.fill "none", S.stroke "#73ebc7", S.strokeWidth "2.2" ] [] :: contacts)
                )
            , div [ class "mesh-legend" ] [ span [] [ text "Pitch circles" ], span [] [ text "Contact path" ] ]
            ]


picker state =
    let
        item study =
            ( study.name, study.name ++ " · " ++ String.fromInt study.pair.input.n ++ ":" ++ String.fromInt study.pair.output.n )

        pick name =
            List.filter (\study -> study.name == name) studies |> List.head |> Maybe.withDefault state.study |> Choose
    in
    Picker.view "Gear pair" pick state.study.name [ ( "", List.map item studies ) ]


scrubber state =
    div [ class "scrubber" ]
        [ Html.input
            [ A.type_ "range"
            , A.min "0"
            , A.max "999"
            , A.step "1"
            , A.value (String.fromInt (floor (fraction state * 1000)))
            , A.attribute "aria-label" "Tooth phase"
            , onInput Scrub
            ]
            []
        , span [] [ text (String.fromInt (floor (fraction state * 100)) ++ "%") ]
        ]


panel state =
    let
        study =
            state.study

        pair =
            study.pair

        n =
            String.fromInt

        fmt x =
            String.fromFloat (toFloat (round (x * 1000)) / 1000)

        d =
            Cycloid.dimensions pair.input.cut pair.output.cut

        mate =
            Cycloid.dimensions pair.output.cut pair.input.cut

        moduleMm =
            2 * pair.input.r / toFloat pair.input.n

        row option =
            button
                [ class
                    ("pair"
                        ++ (if option == study then
                                " chosen"

                            else
                                ""
                           )
                    )
                , title (option.left ++ " → " ++ option.right)
                , onClick (Choose option)
                ]
                [ text option.name, span [] [ text (n option.pair.input.n ++ " : " ++ n option.pair.output.n) ] ]

        spec k str =
            div [ class "spec" ] [ span [] [ text k ], Html.strong [] [ text str ] ]
    in
    Html.aside [ class "pair-panel", A.attribute "aria-label" "Gear meshing" ]
        [ div [ class "list" ] (div [ class "caption" ] [ text "GEAR PAIRS", span [] [ text "TEETH" ] ] :: List.map row studies)
        , div [ class "details" ]
            [ div [ class "caption" ] [ text "MODEL GEOMETRY" ]
            , spec "Output / input" (fmt (toFloat pair.input.n / toFloat pair.output.n) ++ "×")
            , spec "Module" (fmt moduleMm ++ " mm")
            , spec "Axle spacing" (fmt (moduleMm * (d.pitch + mate.pitch)) ++ " mm")
            , spec "Root clearance" (fmt (moduleMm * (d.pitch - d.root - mate.tip + mate.pitch) * 1000) ++ " µm")
            , spec "Contact ratio" (fmt ((d.roll + mate.roll) / pi))
            , div [ class "mesh-note" ] [ text "Tooth form after ETA's 6497 drawings. Not factory dimensions." ]
            ]
        ]
