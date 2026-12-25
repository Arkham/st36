module Overlay exposing (..)

import Format
import Html exposing (Html, a, aside, button, div, input, p, span, text)
import Html.Attributes exposing (attribute, class, classList, href, target, type_, value)
import Html.Events exposing (onClick, onInput)
import Picker
import Ui exposing (pressed)


type alias Pair =
    { id : String, title : String, detail : String, source : ( String, String ) }


gallery =
    ( "HengChrono", "https://hengchrono.com/product/st3600-movement/" )


video time =
    ( "Teardown frame", "https://www.youtube.com/watch?v=BPPZxUGQjVA&t=" ++ time ++ "s" )


drawing =
    "https://static.wixstatic.com/media/8f14cb_5cd90644b12047168853959487d68bfd~mv2.jpg"


assembled =
    Pair "Bridges" "Assembled back" "Follow the curved train bridge past the centre jewel to the single-screw escape bridge." gallery


pairs =
    [ assembled
    , Pair "Cased" "Cased movement" "Compare the four striped bridges, click nose and radial brushing with an independent specimen." ( "KeepTheTime", "https://calibercorner.com/seagull-caliber-ty3600/" )
    , Pair "BarrelBridge" "Bare barrel bridge" "Check the opposing scallops, recessed wheel seats and winding-pinion window with the ratchet and crown wheel lifted." ( "ST36 teardown · 59:03", "https://www.youtube.com/watch?v=rxVhJmZDFO8&t=3543s" )
    , Pair "Train" "Wheel train" "Follow the spokes of the centre wheel down through the going train." (video "968")
    , Pair "Plate" "Pallet bridge" "Check the two fasteners and the opening around the roller." (video "512")
    , Pair "Works" "Dial-side works" "Compare the plain plate, setting jumper and three holes in the minute wheel." gallery
    , Pair "Keyless" "Keyless works" "Locate the sliding pinion and winding pinion on the stem." (video "1250")
    , Pair "Shock" "Balance shock setting" "Check the split tips, heel and waist over the cap jewel." gallery
    , Pair "Plan" "ST36 drawing" "The dial plan registers the mainplate, dial feet and small seconds 10.25 mm left of centre. Dimensions are in millimetres." ( "Sea-Gull drawing", drawing )
    , Pair "PlateBack" "Mainplate · back" "Check the barrel land, the stepped train pocket and the offset dial-foot clamp in its counterbore." ( "ST36 teardown · 1:00:30", "https://www.youtube.com/watch?v=rxVhJmZDFO8&t=3630s" )
    , Pair "PlateDial" "Mainplate · dial" "Follow the countersunk bridge holes and the raised centres of the four wheel recesses. The setting lever is still fitted." ( "ST36 teardown · 33:10", "https://www.youtube.com/watch?v=rxVhJmZDFO8&t=1990s" )
    , Pair "ForkBridge" "Pallet bridge · detail" "Both screws are out. Compare the isolated bridge with the jewel nose, locating holes and diagonal roller opening in the photograph." ( "ST36 teardown · 46:50", "https://www.youtube.com/watch?v=rxVhJmZDFO8&t=2810s" )
    ]


type Mode
    = Fade
    | Edges
    | Colour


type alias State =
    { pair : Pair, mode : Mode, opacity : Int, zoomed : Bool }


initial : State
initial =
    State assembled Fade 50 False


type Msg
    = Choose Pair
    | Show Mode
    | Blend Int
    | Zoom


update : Msg -> State -> State
update msg state =
    case msg of
        Choose pair ->
            { state | pair = pair, zoomed = False }

        Show mode ->
            { state | mode = mode }

        Blend amount ->
            { state | opacity = clamp 0 100 amount }

        Zoom ->
            { state | zoomed = not state.zoomed }


panel : State -> Html Msg
panel state =
    let
        row i pair =
            div [ classList [ ( "row", True ), ( "active", pair == state.pair ) ] ]
                [ button [ class "part", onClick (Choose pair), pressed (pair == state.pair) ]
                    [ span [ class "pair-number" ] [ text (Format.two (i + 1)) ], text pair.title ]
                ]
    in
    aside [ class "overlay-panel", attribute "aria-label" "Photo overlays" ]
        [ div [ class "list" ] (div [ class "caption" ] [ text "PHOTOS · REFERENCE" ] :: List.indexedMap row pairs)
        , div [ class "overlay-note" ]
            [ div [ class "caption" ] [ text state.pair.title ]
            , p [] [ text state.pair.detail ]
            , p [] [ text "Alignment is approximate. Lighting and the positions of moving parts can differ." ]
            , a [ href (Tuple.second state.pair.source), target "_blank", attribute "rel" "noopener" ] [ text (Tuple.first state.pair.source ++ " ↗") ]
            ]
        ]


picker : State -> Html Msg
picker state =
    let
        pick id =
            List.filter (\pair -> pair.id == id) pairs |> List.head |> Maybe.withDefault state.pair |> Choose
    in
    Picker.view "Comparison" pick state.pair.id [ ( "", List.map (\pair -> ( pair.id, pair.title )) pairs ) ]


controls : State -> Html Msg
controls state =
    let
        toggle mode label =
            button [ onClick (Show mode), pressed (mode == state.mode), classList [ ( "chosen", mode == state.mode ) ] ] [ text label ]
    in
    div [ class "card overlay-controls" ]
        [ div [ class "control-row" ]
            [ div [ class "segmented" ] [ toggle Fade "Fade", toggle Edges "Edges", toggle Colour "Red / cyan" ]
            , button [ class "readout", onClick Zoom, pressed state.zoomed, attribute "title" "Zoom and drag to pan" ]
                [ text
                    (if state.zoomed then
                        "Fit"

                     else
                        "2×"
                    )
                ]
            ]
        , if state.mode == Fade then
            div [ class "control-row" ]
                [ button [ class "end", onClick (Blend 0) ] [ text "Photo" ]
                , input [ type_ "range", attribute "aria-label" "Model opacity", value (String.fromInt state.opacity), onInput (String.toInt >> Maybe.withDefault 50 >> Blend) ] []
                , button [ class "end", onClick (Blend 100) ] [ text "Model" ]
                , button [ class "readout", attribute "title" "Reset to 50%", onClick (Blend 50) ] [ text (String.fromInt state.opacity ++ "%") ]
                ]

          else
            div [ class "control-row overlay-legend" ] [ span [] [ text "Red · photo" ], span [] [ text "Cyan · model" ] ]
        ]


tip : State -> ( String, String )
tip state =
    if state.zoomed then
        ( "Drag to pan", "Fit to zoom out" )

    else if state.mode == Fade then
        ( "Slide to compare", "2× to zoom in" )

    else
        ( "Red and cyan mark differences", "2× to zoom in" )
