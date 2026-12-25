port module ClickExport exposing (main)

import Bridges
import Cad
import Click
import Json.Encode as E
import Platform
import Workshop exposing (..)


port output : E.Value -> Cmd msg



-- Climb from the lock to the first release, drop onto the next tooth, recoil.


poses =
    let
        rise i =
            ( i / 16, Click.lift (i / 16) )

        ( high, low ) =
            ( Click.lift Click.release, Click.lift Click.overtravel )

        snap i =
            ( Click.release, high + (low - high) * i / 6 )

        recoil i =
            let
                phase =
                    Click.overtravel * (1 - i / 9)
            in
            ( 1 + phase, Click.lift phase )
    in
    series 48 rise ++ series 7 snap ++ series 10 recoil


encode ( phase, angle ) =
    let
        joint ( x, y ) a =
            E.object [ ( "x", E.float x ), ( "y", E.float y ), ( "angle", E.float a ) ]
    in
    E.object [ ( "ratchet", joint barrel (-Click.pitch * phase) ), ( "click", joint click angle ), ( "spring", Cad.encodeSolid (Cad.raise deckLevel (Bridges.clickWire angle)) ) ]


main : Program () () Never
main =
    Platform.worker { init = \_ -> ( (), output (E.list encode poses) ), update = \msg _ -> never msg, subscriptions = \_ -> Sub.none }
