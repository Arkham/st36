module CrownTest exposing (suite)

import Click
import Clutch
import Crown exposing (Action(..), Position(..))
import Drive
import Expect
import Lever
import Mainspring
import Test exposing (Test, describe, test)
import Time


stroke reserve actions =
    List.foldl (\action ( state, energy ) -> Crown.update energy action state) ( Crown.initial, reserve ) actions


near =
    Expect.within (Expect.Absolute 1.0e-7)



-- One crown turn moves the ratchet by thirteen of its 57 teeth.


perTurn =
    Mainspring.secondsPerTurn * 13 / 57


suite : Test
suite =
    describe "ST36 manual crown"
        [ test "local time sets all three hands without shifting the escapement" <|
            \_ ->
                let
                    sample =
                        Lever.sample Lever.amplitude 1234.75

                    elapsed =
                        Drive.elapsed sample

                    stamp =
                        Time.millisToPosix 23520

                    state =
                        Crown.synchronize (Time.customZone 345 []) stamp elapsed Crown.initial

                    shown =
                        Drive.frame state 9000 sample

                    nominal =
                        Drive.frame Crown.initial 9000 sample

                    local =
                        5 * 3600 + 45 * 60 + 23.5

                    sameDirection expected actual =
                        Expect.all [ \_ -> near (sin expected) (sin actual), \_ -> near (cos expected) (cos actual) ] ()
                in
                Expect.all
                    [ \_ -> Expect.equal "05:45:23" (Crown.readout elapsed state)
                    , \_ -> sameDirection (2 * pi * local / 43200) (degrees -55.5 + shown.hours.angle)
                    , \_ -> sameDirection (2 * pi * local / 3600) (degrees 54 + shown.minutes.angle)
                    , \_ -> sameDirection (2 * pi * local / 60) shown.secondsHand.angle
                    , \_ -> near nominal.seconds.angle shown.seconds.angle
                    , \_ -> near nominal.drum.angle shown.drum.angle
                    ]
                    ()
        , test "a local clock refresh preserves manual setting across midnight" <|
            \_ ->
                let
                    ( manual, _ ) =
                        stroke 1 [ Pull Time, Adjust 15 ]

                    state =
                        Crown.synchronize (Time.customZone -60 []) (Time.millisToPosix (55 * 60000)) 50 manual
                in
                Expect.equal "12:10:00" (Crown.readout 50 state)
        , test "a button stroke reaches the same hard stop as a manual wind" <|
            \_ ->
                let
                    ( s, amount ) =
                        stroke (Mainspring.capacity - 1000) [ WindTurn, WindTurn ]

                    ( _, start ) =
                        Crown.preview s amount

                    ( _, end ) =
                        Crown.preview (Crown.advance 0.5 s) amount
                in
                Expect.all [ \_ -> near (Mainspring.capacity - 1000) start, \_ -> near Mainspring.capacity end ] ()
        , test "a full turn winds 13 ratchet teeth; the return freewheels" <|
            \_ ->
                let
                    ( state, reserve ) =
                        stroke 0 [ Drag 1 30, Drag 4 90 ]
                            |> Tuple.mapFirst (Crown.advance 1)
                            |> (\( s, energy ) -> Crown.update energy (Drag 5 0) s)
                            |> (\( s, energy ) -> Crown.update energy (Release False) s)
                in
                Expect.all [ \_ -> near perTurn reserve, \_ -> near 0 state.turns, \_ -> near 0 state.offset ] ()
        , test "winding stops the moment the crown is let go" <|
            \_ ->
                let
                    ( dragged, stored ) =
                        stroke 0 [ Drag 0 450 ] |> Tuple.mapFirst (Crown.advance 0.03)

                    ( _, seen ) =
                        Crown.preview dragged stored

                    ( released, kept ) =
                        Crown.update stored (Release False) dragged

                    ( rested, final ) =
                        Crown.preview (Crown.advance 1 released) kept
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 0 seen
                    , \_ -> Expect.lessThan stored seen
                    , \_ -> near seen kept
                    , \_ -> near seen final
                    , \_ -> Expect.atMost 1 (rested.click.strikes - dragged.click.strikes)
                    , \_ -> Expect.equal False (Crown.moving (Crown.advance 1 released))
                    ]
                    ()
        , test "the beak rolls up, drops once per tooth, then recoils to its lock" <|
            \_ ->
                let
                    ( state, reserve ) =
                        stroke 0 [ WindTurn ]

                    at dt =
                        let
                            ( shown, available ) =
                                Crown.preview (Crown.advance dt state) reserve
                        in
                        Drive.frame shown available (Lever.atAngle 0 0)

                    before =
                        at 0

                    raised =
                        at ((1 + Click.overtravel - 0.05) / 18)

                    dropped =
                        at ((1 + Click.overtravel) / 18)

                    final =
                        at 1.5
                in
                Expect.all
                    [ \_ -> Expect.greaterThan (degrees 48) raised.click.angle
                    , \_ -> Expect.equal 0 raised.strikes
                    , \_ -> Expect.equal 1 dropped.strikes
                    , \_ -> Expect.within (Expect.Absolute (degrees 1)) (degrees 38.7) dropped.click.angle
                    , \_ -> Expect.equal 13 final.strikes
                    , \_ -> near 0 final.click.angle
                    , \_ -> near (-13 * Click.pitch) (final.arbor.angle - before.arbor.angle)
                    , \_ -> near (13 * 2 * pi / 36) (final.crownWheel.angle - before.crownWheel.angle)
                    ]
                    ()
        , test "the crown clicks once as it lands in each notch, never on a half-pull" <|
            \_ ->
                let
                    run actions =
                        List.foldl (\action s -> Crown.update 0 action s |> Tuple.first |> Crown.advance 0.02) Crown.initial actions

                    rest n s =
                        List.foldl (\_ -> Crown.advance 0.02) s (List.range 1 n)

                    out =
                        run [ Pull Time ]
                in
                Expect.all
                    [ \_ -> Expect.equal 0 out.detents
                    , \_ -> Expect.equal 1 (rest 40 out).detents
                    , \_ -> Expect.equal 2 (rest 40 out |> Crown.update 0 (Pull In) |> Tuple.first |> rest 40).detents
                    , \_ -> Expect.equal 0 (run [ Drag 9 0, Release False ] |> rest 40).detents
                    ]
                    ()
        , test "turning back slips ten teeth a turn without unwinding" <|
            \_ ->
                let
                    ( state, reserve ) =
                        stroke 9000 [ Turn -1 ]

                    frame turns =
                        Drive.frame (Tuple.first (stroke 9000 [ Turn turns ])) 9000 (Lever.atAngle 0 0)

                    ramp =
                        frame (-0.7 / Clutch.teeth)
                in
                Expect.all
                    [ \_ -> near 9000 reserve
                    , \_ -> near -1 state.turns
                    , \_ -> Expect.equal 0 state.click.strikes
                    , \_ -> Expect.equal 10 (frame -1).slips
                    , \_ -> near 0 (frame -1).controls.clutch
                    , \_ -> Expect.lessThan -0.085 ramp.controls.clutch
                    , \_ -> Expect.greaterThan 0.01 ramp.controls.yoke.angle
                    , \_ -> near 0 ramp.controls.wind
                    ]
                    ()
        , test "the clutch takes up the gap before it winds, then turns with the pinion" <|
            \_ ->
                let
                    ( state, reserve ) =
                        stroke 0 [ Turn (-0.5 / Clutch.teeth), Turn 1 ]

                    aligned dt =
                        let
                            ( shown, available ) =
                                Crown.preview (Crown.advance dt state) reserve

                            c =
                                (Drive.frame shown available (Lever.atAngle 0 0)).controls

                            teeth =
                                (c.turn - c.wind) * Clutch.teeth / (2 * pi)
                        in
                        teeth - toFloat (round teeth)
                in
                Expect.all
                    [ \_ -> near (0.95 * 13) state.click.input
                    , \_ -> near 0 state.lag
                    , \_ -> List.map aligned [ 0, 0.05, 0.13, 0.4, 0.8, 1.2, 2 ] |> List.map abs |> List.maximum |> Maybe.withDefault 1 |> near 0
                    ]
                    ()
        , test "only accepted forward travel produces impacts" <|
            \_ ->
                let
                    strikes start actions =
                        let
                            ( state, _ ) =
                                stroke start actions
                        in
                        (Crown.advance 5 state).click.strikes
                in
                Expect.all
                    [ \_ -> Expect.equal 0 (strikes 0 [ Turn -1 ])
                    , \_ -> Expect.equal 0 (strikes 0 [ Pull Time, Turn 1 ])
                    , \_ -> Expect.equal 0 (strikes Mainspring.capacity [ WindTurn ])
                    , \_ -> Expect.equal 2 (strikes (Mainspring.capacity - 1000) [ WindTurn, WindTurn ])
                    , \_ -> Expect.equal 13 (strikes 0 [ Drag 0 45, Drag 0 90 ])
                    , \_ -> Expect.equal 0 (strikes 0 [ Drag 0 45, Drag 0 90, Release False ])
                    , \_ -> Expect.equal 57 (strikes 0 [ WindArbor ])
                    ]
                    ()
        , test "positive winding ends at the hard stop" <|
            \_ ->
                let
                    ( state, reserve ) =
                        stroke (Mainspring.capacity - 0.1 * perTurn) [ Turn 1, Turn 1 ]
                in
                Expect.all [ \_ -> near Mainspring.capacity reserve, \_ -> near 0.1 state.turns ] ()
        , test "a drag climbs the cam and snaps into the next notch, then returns" <|
            \_ ->
                let
                    drag x s =
                        Crown.update 0 (Drag x 0) s |> Tuple.first

                    peak =
                        drag 20 Crown.initial |> Crown.advance 0.2

                    past =
                        drag 24 peak |> Crown.advance 0.02

                    end =
                        Crown.advance 0.1 past

                    home =
                        Crown.update 0 (Pull In) end |> Tuple.first |> Crown.advance 0.25
                in
                Expect.all
                    [ \_ -> near (20 / 36) peak.slide
                    , \_ -> Expect.equal In peak.position
                    , \_ -> Expect.equal Time past.position
                    , \_ -> Expect.greaterThan peak.slide past.slide
                    , \_ -> Expect.lessThan 1 past.slide
                    , \_ -> near 1 end.slide
                    , \_ -> near 0 home.slide
                    ]
                    ()
        , test "the clutch registers to a space at any clock phase and stays meshed when setting either way" <|
            \_ ->
                let
                    sample =
                        Lever.sample Lever.amplitude 17235.2

                    check ( clock, turns ) =
                        let
                            ( wound, _ ) =
                                stroke 0 [ Turn 0.638 ]

                            base =
                                Crown.align (Drive.elapsed sample) { wound | epoch = clock }

                            ( engaged, _ ) =
                                Crown.update 0 (Pull Time) base

                            ( adjusted, _ ) =
                                Crown.update 0 (Turn turns) (Crown.advance 0.25 engaged)

                            view =
                                Drive.frame adjusted 0 sample
                        in
                        near 1 (cos (11 * view.controls.turn - 16 * view.setting.angle))
                in
                Expect.all (List.map (\pair _ -> check pair) [ ( 1384.16, 0 ), ( -4280.72, 0.25 ), ( 20820.5, -2.6 ) ]) ()
        , test "an axial stroke cannot also wind or move the hands" <|
            \_ ->
                let
                    ( state, reserve ) =
                        stroke 500 [ Drag 19 2, Drag 33 60, Release False ]
                in
                Expect.all [ \_ -> Expect.equal Time state.position, \_ -> near 500 reserve, \_ -> near 0 state.offset ] ()
        , test "pull, turn backwards past midnight, push in and wind" <|
            \_ ->
                let
                    ( state, reserve ) =
                        stroke 0 [ Pull Time, Adjust -660, Drag -34 0, Release False, Turn 1 ]
                in
                Expect.all [ \_ -> Expect.equal In state.position, \_ -> Expect.equal "11:09:07" (Crown.readout 7 state), \_ -> near perTurn reserve ] ()
        , test "setting advances motion work, not the going train or arbor" <|
            \_ ->
                let
                    ( state, reserve ) =
                        stroke 9000 [ Release True, Drag 0 90, Release False ]

                    sample =
                        Lever.atAngle 0 0

                    before =
                        Drive.frame Crown.initial 9000 sample

                    after =
                        Drive.frame (Crown.advance 0.25 state) reserve sample
                in
                Expect.all [ \_ -> near 9000 reserve, \_ -> near (11 / 6 * pi) after.minutes.angle, \_ -> near (11 / 72 * pi) after.hours.angle, \_ -> near before.centre.angle after.centre.angle, \_ -> near before.seconds.angle after.seconds.angle, \_ -> near before.arbor.angle after.arbor.angle, \_ -> near 0.84 after.controls.slide, \_ -> near -0.7173 after.controls.clutch ] ()
        ]
