port module CadExport exposing (main)

import Bridges
import Cad
import Dial
import Json.Encode as E
import Oscillator
import Plate
import Shock
import Train
import Workshop exposing (..)


port output : E.Value -> Cmd msg


sections =
    [ ( "Dial & hands", Dial.parts )
    , ( "Motion work", Plate.motion )
    , ( "Balance", (screw Bridges.bridgeScrew "cockBolt" "Balance cock screw" Bridges.cockFoot 4.54 |> level deckLevel) :: Shock.upper Oscillator.parts (level deckLevel Bridges.cock) )
    , ( "Escapement", List.map (level escapementLevel) (Bridges.forkBridge ++ [ Train.fork ]) )
    , ( "Winding", List.map (level deckLevel) Bridges.power )
    , ( "Bridges", List.map (level deckLevel) (Bridges.barrelBridge ++ Bridges.train ++ Bridges.escapeBridge) )
    , ( "Wheel train", List.take 1 Train.train )
    , ( "Barrel", List.map (level deckLevel) Train.motor )
    , ( "Wheel train", List.drop 1 Train.train )
    , ( "Keyless work", Plate.keyless )
    , ( "Mainplate", Shock.lower [] Plate.base )
    ]


explodedLevels =
    [ "minuteHand secondsHand"
    , "hourHand"
    , "dial"
    , "hour"
    , "cannon jumperBolt lowerSpring"
    , "jumper lowerCap"
    , "minute intermediate setting lowerSeat"
    , "yokeSpring yoke lowerHole"
    , "winding clutch lever"
    , "plate stem"
    , "escape fork settingBolt lid"
    , "third forkBridge arbor"
    , "fourth forkBolt0 forkBolt1 staff spring"
    , "balance drum"
    , "hairspring"
    , "centre"
    , "trainBridge barrelBridge escapeBridge cock"
    , "washer clickSpring studCarrier regulator upperHole"
    , "ratchet crownWheel click index upperSeat"
    , "barrelBolt0 barrelBolt1 trainBolt0 trainBolt1 trainBolt2 escapeBolt upperCap"
    , "ratchetBolt clickBolt crownBolt cockBolt keeper"
    ]


explodedLevel id =
    explodedLevels |> List.indexedMap (\i line -> ( i - 9, String.words line )) |> List.filter (Tuple.second >> List.member id) |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault 0


turnings id =
    case id of
        "plate" ->
            Plate.turnings

        "barrelBridge" ->
            Bridges.turnings

        _ ->
            []


encode group p =
    E.object [ ( "turnings", E.list (\( ( x, y ), inner, outer ) -> E.list E.float [ x, y, inner, outer ]) (turnings p.id) ), ( "level", E.int (explodedLevel p.id) ), ( "group", E.string group ), ( "id", E.string p.id ), ( "name", E.string p.name ), ( "solid", Cad.encodeSolid p.solid ) ]


main : Program () () Never
main =
    Platform.worker { init = \_ -> ( (), output (E.list identity (List.concatMap (\( group, items ) -> List.map (encode group) items) sections)) ), update = \msg _ -> never msg, subscriptions = \_ -> Sub.none }
