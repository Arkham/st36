module DisassemblyTest exposing (suite)

import Bridges
import Disassembly
import Expect
import Plate
import Shock
import Test exposing (Test, describe, test)


suite : Test
suite =
    let
        number i part =
            { id = part.id, number = i + 1, name = part.name }

        steps =
            Bridges.forkBridge
                ++ Bridges.barrelBridge
                ++ Bridges.train
                ++ Bridges.escapeBridge
                |> List.indexedMap number
                |> Disassembly.plan
    in
    describe "Disassembly groups"
        [ test "each carrier leaves unseen with its pierced jewel" <|
            \_ ->
                let
                    settings =
                        Shock.upper [] Bridges.cock ++ Shock.lower [] Plate.base |> List.indexedMap number |> Disassembly.plan
                in
                Expect.all
                    [ \_ -> Expect.equal [ ( 1, 1 ), ( 2, 2 ), ( 3, 4 ), ( 5, 5 ), ( 6, 6 ), ( 7, 7 ), ( 8, 9 ), ( 10, 10 ) ] (List.map (\s -> ( s.first, s.last )) settings)
                    , \_ -> Expect.equal (Disassembly.at 3 settings) (Disassembly.at 4 settings)
                    , \_ -> Expect.equal (Disassembly.at 8 settings) (Disassembly.at 9 settings)
                    , \_ -> Expect.equal [ "Upper pierced jewel", "Lower pierced jewel" ] (List.filter (\s -> s.first /= s.last) settings |> List.map .name)
                    ]
                    ()
        , test "only matching consecutive screws share a step" <|
            \_ ->
                steps
                    |> List.map (\s -> ( s.first, s.last ))
                    |> Expect.equal [ ( 1, 2 ), ( 3, 3 ), ( 4, 5 ), ( 6, 6 ), ( 7, 9 ), ( 10, 10 ), ( 11, 11 ), ( 12, 12 ) ]
        , test "any of the three train screws selects the same removal" <|
            \_ ->
                List.map (\n -> Disassembly.at n steps) [ 7, 8, 9 ]
                    |> Expect.equal (List.repeat 3 (Disassembly.Step 7 9 5 "Train bridge screws" Disassembly.Screws))
        , test "a different screw family starts a new step even if adjacent" <|
            \_ ->
                List.take 2 Bridges.forkBridge
                    ++ List.take 2 Bridges.barrelBridge
                    |> List.indexedMap number
                    |> Disassembly.plan
                    |> List.map .name
                    |> Expect.equal [ "Pallet bridge screws", "Barrel bridge screws" ]
        ]
