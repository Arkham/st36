port module Main exposing (main)

import Balance
import Bench
import Browser
import Browser.Events
import Crown
import Disassembly
import Drive
import Format exposing (fixed, two)
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onBlur, onClick, onFocus, onInput, onMouseEnter, onMouseLeave)
import Json.Decode as D
import Lever
import Mainspring
import Mesh
import Overlay
import Picker
import Task
import Time
import Ui exposing (btn, icon, pressed, tool)


type alias CadStatus =
    { ready : Bool, message : String, counts : List Int, gaps : List { key : String, mm : Float } }


port cadStatus : (CadStatus -> msg) -> Sub msg


port stepFound : (Bool -> msg) -> Sub msg


port cadCommand : { action : String, state : State } -> Cmd msg


port meshSize : ({ width : Float, height : Float } -> msg) -> Sub msg


port meshZoom : (Float -> msg) -> Sub msg


port meshDrag : (Float -> msg) -> Sub msg


port render : State -> Cmd msg


port animate : Drive.Frame -> Cmd msg


port crownDrag : ({ along : Float, across : Float } -> msg) -> Sub msg


port crownRelease : (Bool -> msg) -> Sub msg


port crownTurn : (Float -> msg) -> Sub msg


port picked : (Int -> msg) -> Sub msg


port camera : Float -> Cmd msg


port pushTab : String -> Cmd msg


port popTab : (String -> msg) -> Sub msg


type alias Entry =
    { number : Int, id : String, name : String, group : String, layer : String, finish : String, volume : String, dimensions : String, solids : Int, bounds : List (List Float) }


type alias Report =
    { pairs : Int, stops : Int, poses : Int, clickPoses : Int, slipPoses : Int, windingPoses : Int, pullPoses : Int, settingPoses : Int, meshes : List String }


type alias Flags =
    { parts : List Entry, tab : String, report : Maybe Report }


type alias State =
    { tab : String, mode : String, step : Int, through : Int, photo : String, blend : Int, compare : Int, reverse : Bool, spread : Int, zoomed : Bool, metal : Bool, audible : Bool, hidden : List String, peeled : List String, selection : String, lens : String, labels : Bool, section : String, cut : Float, cadPage : String, ghost : Bool, area : String, control : String, cycle : Int, probe : String, shift : Int, pair : Mesh.Frame }


type alias Model =
    { state : State, parts : List Entry, steps : List Disassembly.Step, hover : Int, sidebar : Bool, focus : Bool, overlay : Overlay.State, notes : Bool, report : Maybe Report, hasStep : Bool, bench : Bench.State, balance : Balance.State, zone : Time.Zone, lastFrame : Maybe Time.Posix, crown : Crown.State, reserve : Float, playing : Bool, speed : Float, stackSpread : Int, mesh : Mesh.State, kernel : CadStatus }


type Msg
    = Tab String
    | Navigate String
    | Inspect Int
    | Over Int
    | Mode String
    | Spread Int
    | Flip
    | Cam Float
    | Sidebar
    | Focus
    | Key String
    | OverlayMsg Overlay.Msg
    | Finish Bool
    | ToggleSound
    | Hide String
    | Select String
    | Isolate
    | Notes
    | Study Bench.Msg
    | Lens Mesh.Msg
    | Play
    | Speed Float
    | Step
    | Tick Time.Posix
    | Sync
    | Clock Time.Zone Time.Posix
    | Refresh
    | CrownAction Crown.Action
    | ShowPower
    | Wind Float
    | Reserve String
    | CadPage String
    | CadResult CadStatus
    | StepFound Bool
    | CadAction String
    | Section String
    | Cut Float
    | Ghost
    | Area String
    | Control String
    | Cycle Int
    | Probe String
    | Shift Int


tabs =
    [ ( "Dial", "Watch" ), ( "Back", "Box" ), ( "Exploded", "Layers" ), ( "Escapement", "Aperture" ), ( "Meshing", "Cog" ), ( "Overlay", "Blend" ), ( "CAD", "Scan" ) ]


tabName key =
    List.filter (\( label, _ ) -> String.toLower label == key) tabs |> List.head |> Maybe.map Tuple.first |> Maybe.withDefault "Dial"


initial key =
    let
        tab =
            if key == "disassembly" then
                "Exploded"

            else
                tabName key
    in
    { tab = tab
    , mode =
        if key == "disassembly" then
            "Sequence"

        else if tab == "Exploded" then
            "Stack"

        else
            ""
    , step = 1
    , through = 1
    , photo = "Bridges"
    , blend = 50
    , compare = 0
    , reverse = tab == "Escapement"
    , spread =
        if tab == "CAD" then
            0

        else
            82
    , zoomed = False
    , metal = True
    , audible = True
    , hidden = []
    , peeled = []
    , selection = ""
    , lens = Bench.initial.lens
    , labels = True
    , section = "Off"
    , cut = 0
    , ghost = False
    , area = ""
    , control = "Section"
    , cycle = 0
    , probe = "staff"
    , shift = 0
    , cadPage = "Report"
    , pair = Mesh.frame Mesh.initial
    }


assembly s =
    List.member s.tab [ "Dial", "Back" ] && s.mode == ""


operable s =
    assembly s || (s.tab == "CAD" && s.mode == "" && s.cadPage /= "Lab" && s.control /= "Cycle" && s.section == "Off" && s.spread == 0)


running m =
    if m.state.tab == "Meshing" then
        m.mesh.playing

    else if m.state.tab == "Escapement" then
        m.bench.playing

    else
        (assembly m.state || m.state.mode == "Stack") && m.playing && Balance.moving m.reserve m.balance


elapsed m =
    Drive.elapsed (Balance.sample m.balance)


refresh =
    Task.perform identity (Task.map2 Clock Time.here Time.now)


sync now m =
    if m.speed == 1 && m.playing && m.reserve > 0 && m.crown.linked then
        { m | crown = Crown.synchronize m.zone now (elapsed m) m.crown }

    else
        m



-- Reserve already in the spring, without strokes still being played out.


wound m =
    Tuple.second (Crown.preview m.crown m.reserve)


frame m =
    let
        ( control, available ) =
            Crown.preview m.crown m.reserve
    in
    animate
        (Drive.frame control
            available
            (if m.state.tab == "Escapement" then
                Bench.sample m.bench

             else if m.state.tab == "CAD" && m.state.control == "Cycle" then
                Lever.study m.state.cycle

             else
                Balance.sample m.balance
            )
        )


send m =
    let
        s =
            m.state

        step =
            Disassembly.at s.step m.steps

        next =
            if s.mode == "Sequence" then
                { s | step = step.first, through = step.last }

            else
                s
    in
    ( { m | state = next }, Cmd.batch [ render next, frame m ] )


initialReserve =
    0.75 * Mainspring.capacity


animating m =
    (running m || (operable m.state && Crown.moving m.crown)) && not m.notes


main : Program Flags Model Msg
main =
    Browser.element
        { init = \flags -> ( { zone = Time.utc, lastFrame = Nothing, state = initial flags.tab, parts = flags.parts, steps = Disassembly.plan flags.parts, hover = 0, sidebar = False, focus = False, overlay = Overlay.initial, notes = False, report = flags.report, hasStep = False, bench = Bench.initial, balance = Balance.initial initialReserve, crown = Crown.initial, reserve = initialReserve, playing = True, speed = 1, stackSpread = 82, mesh = Mesh.initial, kernel = CadStatus False "Open CASCADE · loading" [] [] }, refresh )
        , update =
            \msg m ->
                let
                    ( next, cmd ) =
                        update msg m
                in
                if animating next then
                    ( next, cmd )

                else
                    ( { next | lastFrame = Nothing }, cmd )
        , view = view
        , subscriptions =
            \m ->
                Sub.batch
                    [ picked Inspect
                    , crownDrag (\v -> CrownAction (Crown.Drag v.along v.across))
                    , crownRelease (Crown.Release >> CrownAction)
                    , crownTurn (Crown.Turn >> CrownAction)
                    , popTab Navigate
                    , cadStatus CadResult
                    , stepFound StepFound
                    , meshDrag (Mesh.Drag >> Lens)
                    , meshSize (Mesh.Resize >> Lens)
                    , meshZoom (Mesh.Zoom >> Lens)
                    , Time.every 60000 (always Refresh)
                    , Browser.Events.onVisibilityChange (always Refresh)
                    , if animating m then
                        Browser.Events.onAnimationFrame Tick

                      else
                        Sub.none
                    , Browser.Events.onKeyDown
                        (D.map2
                            (\tag key ->
                                Key
                                    (if List.member tag [ "INPUT", "SELECT" ] && key /= "Escape" then
                                        ""

                                     else
                                        key
                                    )
                            )
                            (D.at [ "target", "tagName" ] D.string)
                            (D.field "key" D.string)
                        )
                    ]
        }


update msg m =
    let
        s =
            m.state

        change next =
            send { m | state = next, hover = 0, sidebar = False }

        inspect n =
            change
                { s
                    | step = clamp 1 (List.length m.parts) n
                    , area = ""
                    , control = "Section"
                    , section = "Off"
                    , cadPage =
                        if s.cadPage == "Lab" then
                            "Parts"

                        else
                            s.cadPage
                    , ghost = False
                    , mode =
                        if s.tab == "CAD" then
                            "Part"

                        else
                            "Sequence"
                    , reverse = False
                    , hidden = []
                    , peeled = []
                    , selection = ""
                }

        advance now dt seconds =
            let
                ( balance, reserve ) =
                    Balance.advance seconds m.reserve m.balance

                crown =
                    Crown.advance (dt / 1000) m.crown

                moved =
                    { m
                        | balance = balance
                        , reserve = reserve
                        , crown =
                            if reserve <= 0 then
                                Crown.unlink crown

                            else
                                crown
                        , lastFrame = now
                    }

                next =
                    case now of
                        Just stamp ->
                            sync stamp moved

                        Nothing ->
                            moved
            in
            ( next, frame next )

        show group =
            let
                selectedGroup =
                    if group == s.selection then
                        ""

                    else
                        group

                before rows =
                    case rows of
                        [] ->
                            []

                        ( name, _, _ ) :: rest ->
                            if name == selectedGroup then
                                []

                            else
                                name :: before rest

                peeled =
                    if selectedGroup == "" then
                        []

                    else
                        before (groups s)

                hidden =
                    if selectedGroup == "" then
                        []

                    else
                        List.filter ((/=) selectedGroup) s.hidden
            in
            send { m | state = { s | selection = selectedGroup, peeled = peeled, hidden = hidden, reverse = False } }
    in
    case msg of
        Tab t ->
            let
                key =
                    String.toLower t

                ( next, cmd ) =
                    update (Navigate key) m
            in
            ( next
            , Cmd.batch
                [ cmd
                , if (t == s.tab && s.mode /= "Sequence") || (key == "disassembly" && s.mode == "Sequence") then
                    Cmd.none

                  else
                    pushTab key
                ]
            )

        Navigate key ->
            let
                start =
                    initial key

                next =
                    { start
                        | step = s.step
                        , metal = s.metal
                        , audible = s.audible
                        , spread =
                            if start.tab == "Exploded" then
                                m.stackSpread

                            else
                                start.spread
                        , lens = m.bench.lens
                        , labels = m.bench.labels
                        , pair = Mesh.frame m.mesh
                    }
            in
            send { m | state = next, crown = Tuple.first (Crown.update m.reserve (Crown.Release False) (Crown.settle m.crown)), overlay = Overlay.initial, notes = False, sidebar = False, hover = 0 }

        Lens action ->
            let
                next =
                    Mesh.update action m.mesh

                st =
                    { s | pair = Mesh.frame next }
            in
            ( { m | state = st, mesh = next, sidebar = m.sidebar && next.study == m.mesh.study }, render st )

        Clock zone now ->
            send (sync now { m | zone = zone })

        Refresh ->
            ( m, refresh )

        Sync ->
            let
                crown =
                    m.crown
            in
            ( { m | playing = True, speed = 1, crown = { crown | offset = 0, pending = 0, linked = True } }, refresh )

        Tick now ->
            let
                dt =
                    case m.lastFrame of
                        Just previous ->
                            toFloat (clamp 0 250 (Time.posixToMillis now - Time.posixToMillis previous))

                        Nothing ->
                            0

                stamped =
                    { m | lastFrame = Just now }
            in
            if s.tab == "Meshing" then
                update (Lens (Mesh.Tick (dt * m.speed))) stamped

            else if s.tab == "Escapement" then
                update (Study (Bench.Tick dt)) stamped

            else
                advance (Just now)
                    dt
                    (if running m then
                        dt * 0.001 * m.speed

                     else
                        0
                    )

        Study action ->
            let
                bench =
                    Bench.update action m.bench

                next =
                    { m | bench = bench, state = { s | lens = bench.lens, labels = bench.labels } }
            in
            if bench.lens /= s.lens || bench.labels /= s.labels then
                send { next | sidebar = bench.lens == s.lens && m.sidebar }

            else
                ( next, frame next )

        CrownAction action ->
            if operable s then
                let
                    ( crown, reserve ) =
                        Crown.update m.reserve action (Crown.align (elapsed m) m.crown)

                    next =
                        { m
                            | crown = crown
                            , reserve = reserve
                            , lastFrame =
                                if animating m then
                                    m.lastFrame

                                else
                                    Nothing
                        }
                in
                if s.tab == "CAD" && s.control /= "Crown" then
                    send { next | state = { s | control = "Crown" } }

                else
                    ( next, frame next )

            else
                ( m, Cmd.none )

        ShowPower ->
            let
                ( back, _ ) =
                    update (Navigate "back") m

                ( selectedModel, cmd ) =
                    update (Select "Barrel") back
            in
            ( { selectedModel | focus = False }
            , Cmd.batch
                [ cmd
                , if s.tab == "Back" then
                    Cmd.none

                  else
                    pushTab "back"
                ]
            )

        Reserve raw ->
            update (Wind (String.toFloat raw |> Maybe.withDefault m.reserve)) m

        ToggleSound ->
            change { s | audible = not s.audible }

        Wind value_ ->
            let
                next =
                    { m
                        | reserve = clamp 0 Mainspring.capacity value_
                        , crown =
                            if value_ <= 0 then
                                Crown.unlink (Crown.settle m.crown)

                            else
                                Crown.settle m.crown
                    }
            in
            ( next, frame next )

        Play ->
            if s.tab == "Meshing" then
                update (Lens Mesh.Play) m

            else if s.tab == "Escapement" then
                update (Study Bench.Play) m

            else if not (Balance.moving m.reserve m.balance) then
                update ShowPower m

            else
                ( { m | playing = not m.playing }, Cmd.none )

        Step ->
            advance Nothing 0 (1 / 6) |> Tuple.mapFirst (\x -> { x | playing = False })

        Speed speed ->
            ( { m | speed = speed }, Cmd.none )

        StepFound found ->
            ( { m | hasStep = found }, Cmd.none )

        CadResult result ->
            ( { m | kernel = result }, Cmd.none )

        CadAction action ->
            ( m, cadCommand { action = action, state = s } )

        CadPage page ->
            if page == "Lab" || s.cadPage == "Lab" then
                send { m | state = { s | cadPage = page, mode = "", section = "Off", area = "", spread = 0, ghost = page == "Lab", control = "Section", shift = 0 } }

            else
                send { m | state = { s | cadPage = page } }

        Ghost ->
            change { s | ghost = not s.ghost }

        Probe id ->
            send { m | state = { s | probe = id, shift = 0 } }

        Shift offset ->
            send { m | state = { s | shift = offset } }

        Area key ->
            change
                { s
                    | area = key
                    , mode = ""
                    , section = "Off"
                    , spread = 0
                    , ghost = False
                    , control = "Section"
                    , cadPage =
                        if s.cadPage == "Lab" then
                            "Report"

                        else
                            s.cadPage
                }

        Control name ->
            if name == "Section" then
                change { s | control = name }

            else
                change
                    { s
                        | control = name
                        , mode = ""
                        , spread = 0
                        , section = "Off"
                        , area =
                            if name == "Cycle" then
                                "escape"

                            else
                                ""
                        , ghost = False
                    }

        Cycle index ->
            change { s | cycle = index }

        Section axis ->
            let
                ( lo, hi ) =
                    limits m axis
            in
            change { s | section = axis, cut = (lo + hi) / 2, spread = 0 }

        Cut v ->
            change { s | cut = v }

        Inspect n ->
            if assembly s then
                case List.drop (n - 1) m.parts |> List.head of
                    Nothing ->
                        ( m, Cmd.none )

                    Just p ->
                        if List.any (\( g, _, _ ) -> g == p.layer) (groups s) then
                            show p.layer

                        else
                            ( m, Cmd.none )

            else if List.member s.tab [ "Escapement", "Meshing" ] then
                ( m, Cmd.none )

            else
                inspect n

        Over n ->
            ( { m | hover = n }, Cmd.none )

        Mode v ->
            if v == "Sequence" then
                update (Tab "Disassembly") m

            else
                let
                    ( next, cmd ) =
                        change { s | mode = v, reverse = False, hidden = [], peeled = [], selection = "" }
                in
                ( next
                , if s.mode == "Sequence" then
                    Cmd.batch [ cmd, pushTab "exploded" ]

                  else
                    cmd
                )

        Select group ->
            show group

        Isolate ->
            change
                { s
                    | peeled = []
                    , reverse = False
                    , hidden =
                        if isolated s then
                            []

                        else
                            others s
                }

        Hide group ->
            let
                selectedGroup =
                    s.selection == group

                hidden =
                    if List.member group (s.hidden ++ s.peeled) then
                        List.filter ((/=) group) s.hidden

                    else
                        group :: s.hidden
            in
            send
                { m
                    | state =
                        { s
                            | hidden = hidden
                            , reverse = False
                            , selection =
                                if selectedGroup then
                                    ""

                                else
                                    s.selection
                            , peeled =
                                if selectedGroup then
                                    []

                                else
                                    List.filter ((/=) group) s.peeled
                        }
                }

        Spread v ->
            send
                { m
                    | state = { s | spread = v }
                    , stackSpread =
                        if s.mode == "Stack" then
                            v

                        else
                            m.stackSpread
                }

        Finish v ->
            change { s | metal = v }

        OverlayMsg action ->
            let
                o =
                    Overlay.update action m.overlay

                next =
                    { s
                        | photo = o.pair.id
                        , blend = o.opacity
                        , zoomed = o.zoomed
                        , compare =
                            case o.mode of
                                Overlay.Fade ->
                                    0

                                Overlay.Edges ->
                                    1

                                Overlay.Colour ->
                                    2
                    }
            in
            ( { m | overlay = o, state = next, sidebar = False }, render next )

        Flip ->
            if assembly s && not (isolated s && List.member s.selection [ "Barrel", "Balance" ]) then
                update
                    (Tab
                        (if s.tab == "Dial" then
                            "Back"

                         else
                            "Dial"
                        )
                    )
                    m

            else
                change { s | reverse = not s.reverse }

        Cam scale ->
            ( m, camera scale )

        Sidebar ->
            ( { m | sidebar = not m.sidebar }, Cmd.none )

        Notes ->
            ( { m | notes = not m.notes }, Cmd.none )

        Focus ->
            ( { m | focus = not m.focus, sidebar = False }, Cmd.none )

        Key k ->
            case k of
                "Escape" ->
                    if m.notes then
                        update Notes m

                    else if m.sidebar then
                        update Sidebar m

                    else if m.focus then
                        update Focus m

                    else
                        update (Tab s.tab) m

                "ArrowRight" ->
                    if s.tab == "Escapement" then
                        update (Study Bench.Next) m

                    else if s.mode == "Sequence" then
                        inspect (s.through + 1)

                    else if s.tab == "Exploded" || detail s then
                        inspect (s.step + 1)

                    else
                        ( m, Cmd.none )

                "ArrowLeft" ->
                    if s.tab == "Exploded" || detail s then
                        inspect (s.step - 1)

                    else
                        ( m, Cmd.none )

                _ ->
                    ( m, Cmd.none )


active b =
    if b then
        " active"

    else
        ""


toolbar m zoom items =
    div [ class "tools" ]
        (div [ class "zoom" ]
            [ tool "Plus" "Zoom in" (zoom 1.25)
            , tool "Minus" "Zoom out" (zoom 0.8)
            , hr [] []
            ]
            :: items
            ++ [ hr [] []
               , if m.focus then
                    tool "Minimize" "Exit focus view" Focus

                 else
                    tool "Maximize" "Focus view" Focus
               ]
        )


soundTool s =
    if s.audible then
        tool "Volume2" "Mute crown sounds" ToggleSound

    else
        tool "VolumeX" "Enable crown sounds" ToggleSound


toggleTool glyph label on action =
    button [ class ("tool" ++ active on), onClick action, title label, attribute "aria-label" label, pressed on ] [ icon glyph ]


hints drag =
    tip drag
        [ span [ class "wheel" ] [ icon "Mouse", text "Scroll to zoom" ]
        , span [ class "pinch" ] [ text "Pinch to zoom" ]
        ]


tip action zoom =
    div [ class "hints" ] (icon "Move3d" :: text action :: i [] [] :: zoom)


masthead =
    div [ class "masthead" ]
        [ h1 [] [ span [ class "maker" ] [ text "SEA-GULL" ], span [ class "calibre" ] [ text "ST36" ] ]
        , div [ class "facts" ] [ text "Manual wind · 17 jewels", span [ class "rate" ] [ text " · 21,600 vph" ], span [ class "hertz" ] [ text " · 3 Hz" ] ]
        ]


finish m =
    let
        choice on name =
            button [ classList [ ( "chosen", on == m.state.metal ) ], pressed (on == m.state.metal), onClick (Finish on) ] [ text name ]
    in
    div [ class "details" ] [ div [ class "caption" ] [ text "FINISH" ], div [ class "segmented" ] [ choice False "Illustration", choice True "Metal" ] ]


numbers step =
    if step.kind == Disassembly.Single then
        two step.last

    else
        two step.first ++ "–" ++ two step.last


partSelect m =
    let
        s =
            m.state

        optionFor p =
            option [ value (String.fromInt p.first), selected (detail s && p.first == s.step) ] [ text (numbers p ++ "   " ++ p.name) ]
    in
    select [ class "part-select", attribute "aria-label" "Browse disassembly steps", onInput (String.toInt >> Maybe.withDefault 1 >> Inspect) ]
        (option [ disabled True, selected (not (detail s)) ] [ text "Browse disassembly steps" ] :: List.map optionFor m.steps)


detail s =
    List.member s.mode [ "Sequence", "Part" ]


tray s =
    s.tab == "Exploded" && s.mode == ""


overlay s =
    s.tab == "Overlay" && s.mode == ""


shown m =
    if m.state.tab == "Exploded" then
        List.filter (Disassembly.carrier >> not) m.parts

    else
        m.parts


selectedPart m =
    let
        number =
            if m.state.mode == "Sequence" then
                (Disassembly.at m.state.step m.steps).last

            else
                m.state.step
    in
    List.drop (number - 1) m.parts |> List.head |> Maybe.withDefault (Entry 1 "" "" "" "" "" "" "" 0 [])


spec k v =
    div [ class "spec" ] [ text k, strong [] [ text v ] ]


study label content =
    div [ class "study-card" ] [ div [ class "caption" ] [ text label ], div [ class "desc" ] [ text content ] ]


dialWorks =
    "Dial-side works"


groups s =
    let
        plate =
            ( "Mainplate", "Disc3", "Turn the plate over to compare the counterbored bridge holes and wheel seats with the stepped barrel well and recessed dial-foot clamps." )
    in
    if s.tab == "Dial" then
        [ ( "Hands", "Watch", "Hour and minute hands at the centre, with small seconds at nine." ), ( "Dial", "CircleDot", "A cut stencil sits over a luminous carrier." ), ( dialWorks, "SlidersHorizontal", "Pull the crown to engage the setting wheels. The minute wheel and its pinion reduce the motion of the minute hand by twelve at the hour hand." ), plate ]

    else
        [ ( "Winding", "GearPair", "The crown wheel turns the ratchet. The click blocks reverse travel." ), ( "Bridges", "Layers", "Separate barrel, train and escape-wheel bridges support the pivots. The balance has its own cock." ), ( "Barrel", "Orbit", "The spring has fixed ends at the arbor and drum." ), ( "Balance", "Aperture", "A three-arm balance oscillates at 3 Hz. Isolate it and flip to see the double roller and impulse jewel beneath the wheel." ), ( "Wheel train", "Cog", "The centre wheel drives the third wheel and then the small-seconds arbor." ), ( "Escapement", "GitFork", "The two pallet stones alternately lock and release the fifteen-tooth escape wheel." ), plate ]


others s =
    let
        names tab =
            groups { s | tab = tab } |> List.map (\( name, _, _ ) -> name)
    in
    names "Dial"
        ++ List.filter (\name -> not (List.member name (names "Dial"))) (names "Back")
        |> List.filter ((/=) s.selection)


isolated s =
    s.hidden == others s && List.isEmpty s.peeled


reserveTime seconds =
    let
        t =
            floor seconds
    in
    [ t // 3600, modBy 60 (t // 60), modBy 60 t ] |> List.map two |> String.join ":"


powerPanel m =
    let
        ms =
            Mainspring.compute (wound m)

        fmt1 v =
            String.fromFloat (toFloat (round (v * 10)) / 10)

        fmt2 v =
            String.fromFloat (toFloat (round (v * 100)) / 100)

        charging =
            if wound m >= Mainspring.capacity * 0.995 then
                "Full wind"

            else
                "Manual wind"
    in
    div [ class "power-panel" ]
        [ div [ class "spec reserve" ] [ span [] [ text "Reserve" ], strong [] [ text (reserveTime (wound m)) ] ]
        , input [ type_ "range", Html.Attributes.min "0", Html.Attributes.max (String.fromFloat Mainspring.capacity), step "1", value (String.fromInt (round (wound m))), attribute "aria-label" "Mainspring reserve in seconds", Html.Events.onInput Reserve ] []
        , spec "Charging" charging
        , spec "Torque" (fmt2 ms.currentTorqueMNm ++ " mN·m")
        , spec "Balance amplitude" (String.fromInt (round (m.balance.arc * 180 / pi)) ++ "°")
        , spec "Turns" (fmt1 ms.currentTurns ++ " of " ++ fmt1 ms.usableTurns)
        , spec "Energy per beat" (fmt1 ms.escapeEnergyPerBeatNJ ++ " nJ")
        , spec "To balance" (fmt1 ms.balanceEnergyPerBeatNJ ++ " nJ")
        , div [ class "segmented" ] [ btn "" (Wind 0) "Let down" [ text "Empty" ], btn "" (CrownAction Crown.WindArbor) "Wind one arbor turn" [ text "+1 turn" ], btn "" (Wind Mainspring.capacity) "Full wind" [ text "Full" ] ]
        , span [ class "energy-note" ] [ text "46 h rated. Torque and energy are estimates from the model spring." ]
        ]


reserveButton m =
    btn "reserve-button"
        ShowPower
        "Estimated power reserve · adjust winding"
        [ span [ class "reserve-track" ] [ span [ style "width" (String.fromFloat (100 * wound m / Mainspring.capacity) ++ "%") ] [] ]
        , text (Format.hours (wound m))
        ]


crownControls m showWorks =
    Html.map CrownAction (Crown.panel (elapsed m) (wound m) showWorks m.crown)


crownFeedback m =
    let
        setting =
            m.crown.position == Crown.Time
    in
    if operable m.state && (m.state.tab /= "CAD" || m.state.control == "Crown") && (setting || m.crown.flash > 0) then
        div [ class "crown-feedback", attribute "role" "status" ]
            [ text
                (if setting then
                    "Set time · " ++ Crown.readout (elapsed m) m.crown

                 else if Mainspring.capacity - wound m < 1 then
                    "Fully wound"

                 else
                    "Wind · " ++ reserveTime (wound m)
                )
            ]

    else
        text ""


layers m =
    let
        s =
            m.state

        row ( name, glyph, _ ) =
            let
                hidden =
                    List.member name (s.hidden ++ s.peeled)

                label =
                    if name == "" then
                        "Full movement"

                    else
                        name
            in
            div [ classList [ ( "row", True ), ( "hidden", hidden ), ( "active", s.selection == name ) ] ]
                [ btn "part"
                    (Select name)
                    (if List.member label [ "Dial", "Escapement" ] then
                        "Select " ++ label

                     else
                        label
                    )
                    [ icon glyph, text label ]
                , if name == "" then
                    text ""

                  else
                    tool
                        (if hidden then
                            "EyeOff"

                         else
                            "Eye"
                        )
                        ((if hidden then
                            "Show "

                          else
                            "Hide "
                         )
                            ++ name
                        )
                        (Hide name)
                ]

        info =
            case List.filter (\( g, _, _ ) -> g == s.selection) (groups s) |> List.head of
                Nothing ->
                    div [ class "details" ]
                        [ node "details" [ class "crown-collapse" ] [ node "summary" [ class "caption" ] [ text "CROWN · WIND & SET TIME" ], crownControls m False ] ]

                Just ( name, _, desc ) ->
                    div [ class "details" ]
                        [ div [ class "caption selection" ] [ h2 [] [ text name ], tool "X" "Clear selection" (Select "") ]
                        , div [ class "desc" ] [ text desc ]
                        , if List.member name [ "Barrel", "Balance" ] then
                            powerPanel m

                          else if List.member name [ dialWorks, "Winding", "Hands" ] then
                            crownControls m (name == dialWorks)

                          else
                            text ""
                        , div [ class "actions" ]
                            [ btn "outline"
                                Isolate
                                "Toggle isolation"
                                [ icon "Scan"
                                , text
                                    (if isolated s then
                                        "Show all"

                                     else if name == "Barrel" then
                                        "Open"

                                     else
                                        "Isolate"
                                    )
                                ]
                            , btn "outline" (Tab "Exploded") "Exploded view" [ icon "Layers", text "Exploded" ]
                            ]
                        ]
    in
    aside []
        [ div [ class "list" ]
            (div [ class "caption" ]
                [ text
                    (if s.tab == "Dial" then
                        "LAYERS · FRONT TO BACK"

                     else
                        "LAYERS · BACK TO FRONT"
                    )
                , tool "RotateCcw" "Show all layers" (Select "")
                ]
                :: List.map row (( "", "Boxes", "" ) :: groups s)
            )
        , info
        ]


choices s =
    case s.tab of
        "Exploded" ->
            [ ( "Stack", "Complete stack" ), ( "", "Numbered tray" ), ( "Sequence", "Disassembly" ) ]

        "CAD" ->
            [ ( "", "Full movement" ), ( "Part", "Isolate" ) ]

        _ ->
            [ ( "", "Full movement" ) ]


metrics p step =
    let
        titleRow =
            div [ class "caption selection" ] [ h2 [] [ text step.name ] ]

        qty =
            step.last - step.first + 1

        contents =
            case step.kind of
                Disassembly.Screws ->
                    [ spec "Quantity" (String.fromInt qty), spec "Finish" p.finish, spec "Volume each" (p.volume ++ " mm³"), spec "Each · mm" p.dimensions ]

                Disassembly.Single ->
                    [ spec "Finish" p.finish, spec "Solid entries" (String.fromInt p.solids), spec "Volume sum" (p.volume ++ " mm³"), spec "Envelope · mm" p.dimensions ]
    in
    div [ class "details" ] (titleRow :: contents)


extent axis p =
    let
        index =
            if axis == "X" then
                0

            else if axis == "Y" then
                1

            else
                2

        at coords =
            List.drop index coords |> List.head |> Maybe.withDefault 0
    in
    case p.bounds of
        [ lo, hi ] ->
            ( at lo, at hi )

        _ ->
            ( 0, 0 )


limits m axis =
    let
        ids =
            String.split "+" m.state.area

        parts =
            if m.state.mode == "Part" then
                [ selectedPart m ]

            else if String.contains "+" m.state.area then
                List.filter (\p -> List.member p.id ids) m.parts

            else
                m.parts
    in
    List.map (extent axis) parts |> List.foldl (\( a, b ) ( lo, hi ) -> ( Basics.min a lo, Basics.max b hi )) ( 100, -100 )


pairName parts key =
    let
        name id =
            List.filter (\p -> p.id == id) parts |> List.head |> Maybe.map .name |> Maybe.withDefault id
    in
    String.split "+" key |> List.map name |> String.join " / "


cadPanel m =
    let
        s =
            m.state

        page label =
            button [ classList [ ( "chosen", s.cadPage == label ) ], onClick (CadPage label) ] [ text label ]

        line title_ value_ =
            div [ class "level-row" ] [ div [] [ div [ class "level-name" ] [ text title_ ], div [ class "level-detail" ] [ text value_ ] ], span [ class "badge pass" ] [ text "PASS" ] ]

        info =
            case m.report of
                Nothing ->
                    [ div [ class "desc" ] [ text "No verification report for this build." ] ]

                Just r ->
                    [ line "Static assembly" (String.fromInt r.pairs ++ " pairs checked"), line "Escapement sweep" (String.fromInt r.poses ++ " poses · fork, roller & wheel"), line "Winding stops" (String.fromInt r.stops ++ " overtravel checks"), line "Click & return spring" (String.fromInt r.clickPoses ++ " poses · seat, pin & beak"), line "Clutch slip" (String.fromInt r.slipPoses ++ " poses · backward turn"), line "Winding pinion & crown wheel" (String.fromInt r.windingPoses ++ " poses · one tooth"), line "Crown pull" (String.fromInt r.pullPoses ++ " poses · stem, lever, yoke & springs"), line "Clutch & setting wheel" (String.fromInt r.settingPoses ++ " poses · crown out"), div [ class "caption" ] [ text "GEAR MESH · 16 PHASES" ] ] ++ List.map (\label -> line label "Clearance + flank engagement") r.meshes

        measured gap =
            button [ class "stack-row", onClick (Area gap.key) ]
                [ div [ class "stack-name" ] [ text (pairName m.parts gap.key) ]
                , div [ class "stack-vals" ] [ span [] [ text "Minimum gap" ], strong [] [ text (fixed 1 (gap.mm * 1000) ++ " µm") ] ]
                ]

        report =
            div [ class "level-list" ] ([ div [ class "caption" ] [ text "NOMINAL VERIFICATION" ], line "Solid validity" (String.fromInt (List.length m.parts) ++ " components · Open CASCADE") ] ++ info ++ [ div [ class "caption" ] [ text "NATIVE CONTACT PAIRS" ] ] ++ List.map measured m.kernel.gaps ++ [ p [ class "desc" ] [ text "Nominal checks only." ] ])

        row p =
            button [ classList [ ( "pair", True ), ( "chosen", s.mode == "Part" && s.step == p.number ) ], onClick (Inspect p.number) ] [ text p.name, span [] [ text (two p.number) ] ]

        layer p =
            let
                ( lo, hi ) =
                    extent "Z" p
            in
            button [ class "stack-row", onClick (Inspect p.number) ]
                [ div [ class "stack-name" ] [ text p.name ]
                , div [ class "stack-vals" ] [ span [] [ text (fixed 3 lo ++ " … " ++ fixed 3 hi) ], strong [] [ text (fixed 3 (hi - lo) ++ " mm") ] ]
                ]

        stack =
            div [ class "stack-list" ] ([ div [ class "caption" ] [ text "VERTICAL STACK · MM" ], p [ class "desc" ] [ text "Nominal Z limits and thickness. The dial seat is at −1.05 mm. Overlapping spans are not additive." ] ] ++ List.map layer (List.sortBy (extent "Z" >> Tuple.first) m.parts))

        lab =
            div [ class "cad-lab" ]
                [ div [ class "caption" ] [ text "LIVE PERTURBATION LAB" ]
                , p [ class "desc" ] [ text ("Shift one component along Z and intersect its solids with the other " ++ String.fromInt (List.length m.parts - 1) ++ " components. Overlaps above 0.00001 mm³ per solid pair appear in red.") ]
                , select [ class "probe", attribute "aria-label" "Test component", onInput Probe ] (List.map (\p -> option [ value p.id, selected (s.probe == p.id) ] [ text p.name ]) m.parts)
                , div [ class "tol-slider" ] [ div [ class "caption" ] [ text "Z OFFSET", span [] [ text (String.fromInt s.shift ++ " µm") ] ], input [ type_ "range", Html.Attributes.min "-200", Html.Attributes.max "200", value (String.fromInt s.shift), attribute "aria-label" "Z offset in micrometres", onInput (String.toInt >> Maybe.withDefault 0 >> Shift) ] [] ]
                , div [ class "actions" ] [ button [ class "outline", disabled (not m.kernel.ready), onClick (CadAction "trial") ] [ text "Run Open CASCADE" ], button [ class "outline", onClick (Shift 0) ] [ text "Reset" ] ]
                , p [ class "desc" ] [ text "The section plane affects the preview only. Checks use complete solids. STEP exports the nominal assembly." ]
                ]
    in
    aside [ class "cad-panel" ]
        [ div [ class "cad-tabs" ] [ div [ class "segmented" ] [ page "Report", page "Stack", page "Lab", page "Parts" ] ]
        , div [ class "cad-body" ]
            [ if s.cadPage == "Parts" then
                div [] (button [ class "pair", onClick (Mode "") ] [ text "Full movement" ] :: List.map row m.parts)

              else if s.cadPage == "Stack" then
                stack

              else if s.cadPage == "Lab" then
                lab

              else
                report
            ]
        , if s.mode == "Part" then
            let
                p =
                    selectedPart m

                ( lo, hi ) =
                    extent "Z" p

                count =
                    List.drop (p.number - 1) m.kernel.counts |> List.head |> Maybe.map String.fromInt |> Maybe.withDefault "…"
            in
            div [ class "details" ] [ div [ class "caption selection" ] [ h2 [] [ text p.name ] ], spec "B-Rep faces" count, spec "Volume sum" (p.volume ++ " mm³"), spec "Z extent · mm" (fixed 3 lo ++ " … " ++ fixed 3 hi) ]

          else
            text ""
        , div [ class "cad-footer" ]
            [ div [ classList [ ( "level-detail kernel-status", True ), ( "collision", String.startsWith "Overlap:" m.kernel.message ) ], attribute "role" "status" ] [ text m.kernel.message ]
            , if s.mode == "Part" then
                button [ class "outline repository", disabled (not m.kernel.ready), onClick (CadAction "export-step") ] [ icon "Download", text "Export part STEP" ]

              else if m.hasStep then
                a [ class "outline repository", href "./st-36.step", attribute "download" "ST36.step" ] [ icon "Download", text "Export STEP" ]

              else
                text ""
            ]
        ]


panel m =
    let
        s =
            m.state

        p =
            selectedPart m

        step =
            Disassembly.at s.step m.steps

        pair i ( key, label ) =
            button [ classList [ ( "pair", True ), ( "chosen", key == s.mode ) ], attribute "aria-label" label, onClick (Mode key) ] [ text label, span [] [ text (two (i + 1)) ] ]

        info =
            case s.mode of
                "Stack" ->
                    study "Assembly axis" "Adjust separation or drag to orbit. Select a part to compare it with its place in the movement."

                "Sequence" ->
                    study (numbers step ++ " · " ++ p.group)
                        (case step.kind of
                            Disassembly.Screws ->
                                "Remove these matching screws together. Each position is highlighted in the movement."

                            Disassembly.Single ->
                                if p.id == "washer" then
                                    "Only the thin sleeve lifts off. The threaded post stays on the barrel bridge."

                                else
                                    "Compare the isolated part with its highlighted position. Earlier steps have been lifted away."
                        )

                _ ->
                    study "Disassembly order" "Select a numbered part to inspect it. Parts are scaled individually in the tray."
    in
    if overlay s then
        Html.map OverlayMsg (Overlay.panel m.overlay)

    else if assembly s then
        layers m

    else if s.tab == "CAD" then
        cadPanel m

    else if s.tab == "Meshing" then
        Html.map Lens (Mesh.panel m.mesh)

    else if s.tab == "Escapement" then
        Html.map Study (Bench.panel m.bench)

    else
        aside [ class "pair-panel build-panel" ]
            [ div [ class "list" ] (div [ class "caption" ] [ text ("ASSEMBLIES · " ++ String.toUpper s.tab) ] :: List.indexedMap pair (choices s) ++ [ partSelect m, info ])
            , if detail s then
                metrics p step

              else if s.mode == "Stack" then
                finish m

              else
                text ""
            ]


slider label hi n suffix action =
    div [ class "card separation" ]
        [ text label
        , input
            [ type_ "range"
            , Html.Attributes.min
                (if suffix == "%" then
                    "0"

                 else
                    "1"
                )
            , Html.Attributes.max (String.fromInt hi)
            , value (String.fromInt n)
            , attribute "aria-label" label
            , onInput (String.toInt >> Maybe.withDefault n >> action)
            ]
            []
        , span [ class "amount" ] [ text (two n ++ suffix) ]
        ]


dock m =
    let
        s =
            m.state

        step =
            Disassembly.at s.step m.steps

        choice ( key, label ) =
            button [ classList [ ( "chosen", s.mode == key ) ], pressed (s.mode == key), onClick (Mode key) ] [ text label ]

        switch =
            div [ class "segmented assembly-switch" ] (List.map choice (choices s))

        separation =
            slider "Separation" 100 s.spread "%" Spread

        transport =
            Ui.transport { playing = running m, play = Play, step = Step, stepLabel = "Advance one beat", speed = m.speed, setSpeed = Speed } []

        axis name =
            button [ classList [ ( "chosen", s.section == name ) ], onClick (Section name) ] [ text name ]

        section =
            let
                ( lo, hi ) =
                    limits m s.section

                segment name =
                    button [ classList [ ( "chosen", s.control == name ) ], onClick (Control name) ] [ text name ]

                tools =
                    if s.cadPage == "Lab" || s.mode == "Part" then
                        text "Section"

                    else
                        div [ class "segmented cad-tools" ] (List.map segment [ "Section", "Cycle", "Crown" ])

                adjust n label =
                    button [ onClick (CrownAction (Crown.Adjust n)) ] [ text label ]
            in
            div [ class "card control-row" ]
                (tools
                    :: (case s.control of
                            "Cycle" ->
                                [ tool "Minus" "Previous pose" (Cycle (modBy Lever.studyPoses (s.cycle - 1))), input [ type_ "range", Html.Attributes.max (String.fromInt (Lever.studyPoses - 1)), attribute "aria-label" "Escapement pose", value (String.fromInt s.cycle), onInput (String.toInt >> Maybe.withDefault 0 >> Cycle) ] [], span [ class "readout" ] [ text (String.fromInt (s.cycle + 1) ++ "/" ++ String.fromInt Lever.studyPoses) ], tool "Plus" "Next pose" (Cycle (modBy Lever.studyPoses (s.cycle + 1))) ]

                            "Crown" ->
                                [ div [ class "segmented" ] [ button [ onClick (CrownAction (Crown.Pull Crown.In)) ] [ text "In" ], button [ onClick (CrownAction (Crown.Pull Crown.Time)) ] [ text "Time" ] ]
                                , span [ class "readout" ] [ text (Crown.readout (elapsed m) m.crown) ]
                                , if m.crown.position == Crown.Time then
                                    div [ class "segmented" ] [ adjust -60 "−1 h", adjust -1 "−1 m", adjust 1 "+1 m", adjust 60 "+1 h" ]

                                  else
                                    button [ class "outline", onClick (CrownAction Crown.WindTurn) ] [ text "Wind one turn" ]
                                ]

                            _ ->
                                [ div [ class "segmented axes" ] (List.map axis [ "Off", "X", "Y", "Z" ]) ]
                                    ++ (if s.section == "Off" then
                                            [ span [ class "note" ] [ text "Slice along an axis" ] ]

                                        else
                                            [ input [ type_ "range", Html.Attributes.min (String.fromFloat lo), Html.Attributes.max (String.fromFloat hi), Html.Attributes.step "0.001", value (String.fromFloat s.cut), attribute "aria-label" "Section plane position in mm", onInput (String.toFloat >> Maybe.withDefault 0 >> Cut) ] []
                                            , span [ class "readout" ] [ text (fixed 3 s.cut ++ " mm") ]
                                            , if s.cadPage == "Lab" then
                                                text ""

                                              else
                                                button [ class "outline", disabled (not m.kernel.ready), onClick (CadAction "section"), title "Cut exact solids in Open CASCADE" ] [ text "Cut" ]
                                            ]
                                       )
                       )
                )

        stepper =
            let
                arrow glyph label target =
                    button [ class "tool", title label, attribute "aria-label" label, disabled (target < 1 || target > List.length m.parts), onClick (Inspect target) ] [ icon glyph ]
            in
            div [ class "transport step-controls" ] [ arrow "ArrowLeft" "Previous part" (step.first - 1), span [ class "readout" ] [ text (numbers step) ], strong [] [ text step.name ], arrow "ArrowRight" "Next part" (step.last + 1) ]

        controls =
            if s.tab == "CAD" then
                if s.section == "Off" && s.mode /= "Part" && s.cadPage /= "Lab" && s.control /= "Crown" then
                    [ separation, section ]

                else
                    [ section ]

            else if detail s then
                [ slider "Disassembly step" (List.length m.steps) step.ordinal (" / " ++ two (List.length m.steps)) (\n -> List.drop (n - 1) m.steps |> List.head |> Maybe.map .first |> Maybe.withDefault 1 |> Inspect), stepper, switch ]

            else if tray s then
                [ switch ]

            else
                [ separation, transport, switch ]

        hoverName =
            List.drop (m.hover - 1) m.parts |> List.head |> Maybe.map .name |> Maybe.withDefault ""
    in
    div [ class "dock" ]
        (if overlay s then
            let
                ( action, zoom ) =
                    Overlay.tip m.overlay
            in
            [ Html.map OverlayMsg (Overlay.controls m.overlay), tip action [ text zoom ] ]

         else
            [ if assembly s then
                transport

              else if s.tab == "Escapement" then
                Html.map Study (Bench.controls m.bench)

              else if s.tab == "Meshing" then
                Ui.transport { playing = m.mesh.playing, play = Lens Mesh.Play, step = Lens Mesh.Next, stepLabel = "Advance phase", speed = m.speed, setSpeed = Speed } [ Html.map Lens (Mesh.scrubber m.mesh) ]

              else
                div [ class "paired" ] controls
            , if tray s then
                div [ class "hints" ]
                    [ text
                        (if m.hover > 0 then
                            two m.hover ++ " · " ++ hoverName

                         else
                            "Select a number to inspect a component"
                        )
                    ]

              else
                hints
                    (if s.tab == "Meshing" then
                        "Drag to turn the teeth"

                     else
                        "Drag to rotate"
                    )
            ]
        )


mobilePicker m =
    let
        s =
            m.state

        opts =
            List.map (\p -> ( String.fromInt p.number, two p.number ++ " · " ++ p.name )) (shown m)
    in
    if overlay s then
        Html.map OverlayMsg (Overlay.picker m.overlay)

    else if s.tab == "Meshing" then
        Html.map Lens (Mesh.picker m.mesh)

    else if s.tab == "Escapement" then
        Html.map Study (Bench.picker m.bench)

    else if s.tab == "CAD" then
        Picker.view "Area of the movement"
            (\v ->
                case String.toInt v of
                    Just n ->
                        Inspect n

                    Nothing ->
                        Area v
            )
            (if s.mode == "Part" then
                String.fromInt s.step

             else
                s.area
            )
            [ ( "", [ ( "", "Full movement" ) ] ), ( "Subsystems", [ ( "barrel", "Open barrel & winding" ), ( "train", "Going train" ), ( "escape", "Escapement" ), ( "balance", "Balance complete" ), ( "upper", "Upper shock setting" ), ( "lower", "Lower shock setting" ), ( "keyless", "Keyless & motion work" ) ] ), ( "Contact pairs", List.map (\gap -> ( gap.key, pairName m.parts gap.key )) m.kernel.gaps ), ( "Components", opts ) ]

    else if detail s then
        Picker.view "Component" (String.toInt >> Maybe.withDefault 1 >> Inspect) (String.fromInt s.step) [ ( "", List.map (\item -> ( String.fromInt item.first, numbers item ++ " · " ++ item.name )) m.steps ) ]

    else
        text ""


lineage =
    let
        source url label =
            a [ href url, target "_blank", rel "noopener noreferrer" ] [ text label ]
    in
    p [ class "desc" ]
        [ text "The split-bridge "
        , source "https://calibercorner.com/seagull-caliber-ty3600/" "Sea-Gull ST36"
        , text " shown here is described as a clone of the "
        , source "https://calibercorner.com/panerai-caliber-op-xi/" "Panerai OP XI"
        , text ". Panerai developed the OP XI by modifying the "
        , source "https://calibercorner.com/eta-unitas-caliber-6497-1-vs-6497-2/" "ETA 6497-2"
        , text ". The dial in this demo is heavily inspired by the legendary "
        , source "https://www.prestigetime.com/Panerai-Luminor-Marina-44mm-pam00111.html" "PAM 111"
        , text "."
        ]


view m =
    let
        s =
            m.state

        mode ( label, glyph ) =
            btn ("mode" ++ active (s.tab == label)) (Tab label) label [ icon glyph, text label ]

        badge p =
            button [ class "number", title (two p.number ++ " · " ++ p.name), attribute "aria-label" (two p.number ++ " " ++ p.name), onMouseEnter (Over p.number), onMouseLeave (Over 0), onFocus (Over p.number), onBlur (Over 0), onClick (Inspect p.number) ] [ span [] [ text (two p.number) ] ]
    in
    div [ classList [ ( "app", True ), ( "paused", not (running m) ), ( "cad-mode", s.tab == "CAD" ), ( "bench-mode", s.tab == "Escapement" ), ( "mesh-mode", s.tab == "Meshing" ), ( "split-mode", s.mode == "Sequence" ), ( "open", m.sidebar ), ( "focus", m.focus ), ( "overlay-mode", overlay s ), ( "construction", s.tab == "Exploded" ), ( "tray-mode", tray s ), ( "part-mode", detail s ) ] ]
        [ header [] [ btn "tool menu" Sidebar "Toggle side panel" [ icon "Menu" ], masthead, div [ class "actions" ] [ tool "Info" "Reconstruction notes & specifications" Notes, btn "outline" (Tab "Disassembly") "Open disassembly" [ icon "Layers", span [] [ text "Disassembly" ] ] ] ]
        , panel m
        , button [ class "scrim", onClick Sidebar ] []
        , main_ []
            [ div [ id "stage" ]
                [ node "watch-stage" [ id "viewport" ] []
                , div [ id "labels" ]
                    (if tray s then
                        List.map badge (shown m)

                     else if s.mode == "Sequence" then
                        [ span [] [ text "Isolated" ], span [] [ text "In context" ] ]

                     else
                        []
                    )
                ]
            , if s.tab == "Meshing" then
                Mesh.overlay m.mesh

              else
                text ""
            , if assembly s || List.member s.tab [ "Meshing", "Escapement" ] then
                btn "status"
                    (if assembly s && m.reserve > 0 then
                        Sync

                     else
                        Play
                    )
                    (if assembly s && m.reserve > 0 then
                        "Sync with browser local time"

                     else
                        "Toggle playback"
                    )
                    [ span [] []
                    , text
                        (if assembly s && not (Balance.moving m.reserve m.balance) then
                            "Stopped"

                         else if assembly s && running m && m.reserve == 0 then
                            "Coasting"

                         else if assembly s && running m && m.balance.arc < 0.95 * Balance.target m.reserve then
                            "Starting"

                         else if assembly s && running m then
                            if m.speed == 1 && m.crown.linked && abs m.crown.offset < 0.0001 then
                                "Local time"

                            else
                                "Sync time"

                         else if running m then
                            "Running"

                         else
                            "Paused"
                        )
                    ]

              else
                text ""
            , if assembly s then
                reserveButton m

              else
                text ""
            , crownFeedback m
            , div [ class "deck" ] [ div [ class "modes" ] (List.map mode tabs), mobilePicker m ]
            , if overlay s || tray s then
                text ""

              else if s.tab == "Meshing" then
                toolbar m (Lens << Mesh.Zoom) [ toggleTool "GearPair" "Fit pair" s.pair.fit (Lens Mesh.Fit), tool "FlipVertical2" "Toggle tilt" (Lens Mesh.Tilt), toggleTool "Eye" "Pitch guides" s.pair.guides (Lens Mesh.ToggleGuides), tool "RotateCcw" "Reset view" (Lens Mesh.Reset) ]

              else if s.tab == "CAD" then
                toolbar m Cam [ toggleTool "Eye" "Transparency" s.ghost Ghost, soundTool s, tool "RotateCcw" "Reset view" (Cam 0) ]

              else
                toolbar m
                    Cam
                    [ toggleTool "FlipVertical2" "Flip movement" s.reverse Flip
                    , if assembly s then
                        soundTool s

                      else
                        text ""
                    , tool "RotateCcw" "Reset view" (Cam 0)
                    ]
            , if s.tab == "Escapement" then
                div [ class "phase-badge" ]
                    [ span []
                        [ text
                            (if m.bench.expanded then
                                "Lift study"

                             else
                                "3 Hz"
                            )
                        ]
                    , text (Bench.phaseName m.bench)
                    ]

              else
                text ""
            , dock m
            ]
        , if m.notes then
            div [ class "notes" ] [ button [ class "veil", onClick Notes, attribute "aria-label" "Dismiss" ] [], div [ class "card details" ] [ div [ class "caption" ] [ text "SEA-GULL · ST36", tool "X" "Close" Notes ], spec "Body / flange" "36.6 / 37.2 mm", spec "Small seconds at nine" "10.25 mm", spec "Frequency" "21,600 vph", spec "Numbered entries" (String.fromInt (List.length m.parts)), lineage, p [ class "desc" ] [ text "Kinematic CAD reconstruction. Steps assume a fully unwound, uncased movement. Geometry and removal order are illustrative, not service instructions." ], p [ class "desc" ] [ text "The drawing sets the external diameters and hand fittings. Bridge outlines and the depth of each wheel and recess are estimates. Use Overlay to compare the reference views." ] ] ]

          else
            text ""
        ]
