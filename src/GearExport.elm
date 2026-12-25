port module GearExport exposing (main)

import Gearing
import Platform


type alias Datum =
    { id : String, x : Float, y : Float, n : Int, r : Float, angle : Float }


port output : List { input : Datum, output : Datum } -> Cmd msg


encode g =
    Datum g.id (Tuple.first g.center) (Tuple.second g.center) g.n g.r g.angle


main : Program () () Never
main =
    Platform.worker { init = \_ -> ( (), output (List.map (\pair -> { input = encode pair.input, output = encode pair.output }) Gearing.pairs) ), update = \msg _ -> never msg, subscriptions = \_ -> Sub.none }
