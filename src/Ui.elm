module Ui exposing (btn, icon, pressed, tool, transport)

import Html exposing (Attribute, Html, button, div, node, text)
import Html.Attributes exposing (attribute, class, classList, title)
import Html.Events exposing (onClick)


icon : String -> Html msg
icon name =
    node "ui-icon" [ attribute "name" name, attribute "aria-hidden" "true" ] []


pressed : Bool -> Attribute msg
pressed on =
    attribute "aria-pressed"
        (if on then
            "true"

         else
            "false"
        )


btn : String -> msg -> String -> List (Html msg) -> Html msg
btn c msg label body =
    button [ class c, onClick msg, title label, attribute "aria-label" label ] body


tool : String -> String -> msg -> Html msg
tool n label msg =
    btn "tool" msg label [ icon n ]


transport : { playing : Bool, play : msg, step : msg, stepLabel : String, speed : Float, setSpeed : Float -> msg } -> List (Html msg) -> Html msg
transport o extra =
    let
        play =
            if o.playing then
                "Pause"

            else
                "Play"

        speed v =
            button [ classList [ ( "speed", True ), ( "active", v == o.speed ) ], onClick (o.setSpeed v) ] [ text (String.fromFloat v ++ "×") ]
    in
    div [ class "transport" ]
        (btn "play" o.play play [ icon play ]
            :: tool "StepForward" o.stepLabel o.step
            :: div [ class "speeds" ] (List.map speed [ 0.1, 0.5, 1, 5 ])
            :: extra
        )
