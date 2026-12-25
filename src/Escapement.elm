module Escapement exposing (Pose, Rotation, pose)

import Lever
import Workshop


type alias Rotation =
    { x : Float, y : Float, angle : Float }


type alias Pose =
    { fork : Rotation, escape : Rotation, balance : Rotation }



-- The assembled STEP pose is the first crossing through the line of centres.


assembled =
    (Lever.atAngle 0 0).escape


pose : Lever.Sample -> Pose
pose sample =
    let
        rotate ( x, y ) angle =
            Rotation x y angle
    in
    { fork = rotate Workshop.pallet sample.fork
    , escape = rotate Workshop.escape (sample.escape - assembled)
    , balance = rotate Workshop.balance sample.balance
    }
