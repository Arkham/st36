port module KeylessExport exposing (main)

import Click
import Clutch
import Crown
import Drive
import Escapement exposing (Rotation)
import Gearing
import Lever
import Platform
import Workshop exposing (stemHeight)


type alias Pose =
    { pull : Float, stemZ : Float, slide : Float, turn : Float, clutch : Float, shift : Float, lever : Rotation, yoke : Rotation, setting : Rotation }


port output : { stroke : List Pose, mesh : List Pose, slip : List Pose, winding : { stemZ : Float, pinion : Int, crown : Int } } -> Cmd msg


slipping lag =
    let
        start =
            Crown.initial

        frame =
            Drive.frame { start | lag = lag, turns = -lag / Clutch.teeth } 0 (Lever.atAngle 0 0)
    in
    pose 0 frame


pose pull frame =
    let
        c =
            frame.controls
    in
    Pose pull c.stemZ c.slide c.turn c.clutch c.shift c.lever c.yoke frame.setting


at pull phase =
    let
        ( engaged, _ ) =
            Crown.update 0 (Crown.Pull Crown.Time) Crown.initial

        ( turned, _ ) =
            Crown.update 0 (Crown.Turn (phase / Clutch.wolfTeeth)) engaged

        frame =
            Drive.frame { turned | slide = pull } 0 (Lever.atAngle 0 0)
    in
    pose pull frame


main : Program () () Never
main =
    let
        sweep =
            { stroke = List.map (\i -> at (toFloat i / 32) 0) (List.range 0 32), mesh = List.map (\i -> at 1 (toFloat i / 32)) (List.range 0 31), slip = List.map (\i -> slipping (toFloat i / 32)) (List.range 0 32), winding = { stemZ = stemHeight, pinion = Click.teethPerTurn, crown = Gearing.winding.output.n } }
    in
    Platform.worker { init = \_ -> ( (), output sweep ), update = \msg _ -> never msg, subscriptions = \_ -> Sub.none }
