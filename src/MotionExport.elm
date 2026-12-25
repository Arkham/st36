port module MotionExport exposing (main)

import Escapement exposing (Pose, pose)
import Lever
import Platform


port output : List Pose -> Cmd msg


main : Program () () Never
main =
    let
        -- With the mainspring down the fork rocks against a stationary wheel.
        unpowered count =
            List.range -6 6 |> List.map (\i -> Lever.held count (toFloat i / 6 * 1.05 * Lever.lift / 2) |> pose)
    in
    Platform.worker { init = \_ -> ( (), output (List.map (Lever.study >> pose) (List.range 0 (Lever.studyPoses - 1)) ++ List.concatMap unpowered [ 0, 1 ]) ), update = \msg _ -> never msg, subscriptions = \_ -> Sub.none }
