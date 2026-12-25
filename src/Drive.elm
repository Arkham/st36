module Drive exposing (Frame, elapsed, frame)

import Click
import Clutch
import Crown
import Escapement exposing (Pose, Rotation)
import Gearing as G
import Hairspring
import Keyless
import Lever
import Mainspring
import Workshop exposing (..)


type alias KeylessPose =
    { stemZ : Float, pull : Float, slide : Float, turn : Float, wind : Float, clutch : Float, shift : Float, lever : Rotation, yoke : Rotation, flash : Float, bare : Bool }


type alias Frame =
    { pose : Pose, controls : KeylessPose, click : Rotation, strikes : Int, slips : Int, detents : Int, centre : Rotation, hairspring : Hairspring.Rig, pack : Mainspring.Pack, reference : Mainspring.Pack, arbor : Rotation, crownWheel : Rotation, seconds : Rotation, secondsHand : Rotation, minutes : Rotation, hours : Rotation, third : Rotation, drum : Rotation, idler : Rotation, intermediate : Rotation, setting : Rotation }



-- The release count holds the entire train still during the free arc.


assembled =
    (Lever.atAngle 0 0).release


elapsed : Lever.Sample -> Float
elapsed sample =
    (sample.release - assembled) / 6


frame : Crown.State -> Float -> Lever.Sample -> Frame
frame control reserve sample =
    let
        spin ( x, y ) angle =
            Rotation x y angle

        -- Both members must start at the same CAD phase, even mid-impulse.
        forward pair theta =
            -theta * toFloat pair.input.n / toFloat pair.output.n

        back pair theta =
            -theta * toFloat pair.output.n / toFloat pair.input.n

        pose =
            Escapement.pose sample

        second =
            back G.fourth pose.escape.angle

        thirdAngle =
            back G.third second

        centre =
            back G.centre thirdAngle

        -- Hand setting slips the cannon pinion on the centre arbor.
        minuteAngle =
            centre + 2 * pi * (control.epoch + control.offset) / 3600

        idler =
            back G.cannon minuteAngle

        intermediateAngle =
            forward G.idler idler

        drumAngle =
            back G.barrel centre

        pack =
            Mainspring.packing reserve

        -- Keep the arbor seated on a whole tooth when setting reserve directly.
        ratchet =
            control.click

        base =
            toFloat (round ((2 * pi * (pack.turns - Mainspring.nominal.turns) - drumAngle) / Click.pitch - ratchet.shown))

        arborAngle =
            -Click.pitch * (base + ratchet.travel)

        slide =
            control.slide

        clutchShift =
            -(max (Clutch.pulled slide) (Clutch.lift control.lag))

        settingAngle =
            forward G.setting intermediateAngle

        -- Clock the face teeth while both the wolf teeth and setting wheel are clear.
        free =
            clamp 0 1 ((Clutch.pulled slide - 0.27) / 0.18)

        engage =
            free * free * (3 - 2 * free)

        windingTurn =
            -2 * pi * control.turns

        -- While the face teeth are meshed the clutch keeps the pinion's phase.
        pinionTurn =
            -2 * pi * ratchet.travel / Click.teethPerTurn

        toothPitch =
            2 * pi / Clutch.teeth

        stray =
            pinionTurn + toothPitch * control.lag - windingTurn

        seated =
            (1 - engage) * (stray - toothPitch * toFloat (round (stray / toothPitch)))

        settingTurn =
            (settingAngle * toFloat G.setting.output.n + 2 * pi * toFloat control.tooth) / Clutch.wolfTeeth

        correction =
            settingTurn - windingTurn

        controls =
            { stemZ = stemHeight
            , pull = slide
            , slide = 0.84 * slide
            , turn = windingTurn + seated + engage * atan2 (sin correction) (cos correction)
            , wind = pinionTurn
            , clutch = clutchShift
            , shift = -clutchShift / Clutch.pulled 1
            , lever = spin Keyless.leverScrew (Keyless.leverThrow * slide)
            , yoke = spin Keyless.yoke (asin (clutchShift / Tuple.second Keyless.yoke))
            , flash = control.flash
            , bare = control.bare
            }
    in
    { pose = pose
    , controls = controls
    , centre = spin origin centre
    , hairspring = Hairspring.rig
    , reference = Mainspring.nominal
    , pack = { pack | turns = Mainspring.nominal.turns + (drumAngle - arborAngle) / (2 * pi) }
    , click = spin click (Click.drive ratchet)
    , strikes = ratchet.strikes
    , slips = Clutch.slips control.lag
    , detents = control.detents
    , arbor = spin barrel arborAngle
    , crownWheel = spin crown (forward G.winding arborAngle)
    , seconds = spin fourth second
    , secondsHand = spin fourth (second + 2 * pi * control.epoch / 60)
    , minutes = spin origin minuteAngle
    , hours = spin origin (back G.hour idler)
    , third = spin third thirdAngle
    , drum = spin barrel drumAngle
    , idler = spin minute idler
    , intermediate = spin intermediate intermediateAngle
    , setting = spin setting settingAngle
    }
