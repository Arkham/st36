module Mainspring exposing (Pack, capacity, compute, coreRadius, driveFactor, nominal, packing, phase, radiusAt, secondsPerTurn, thickness, turns)

import Gearing



-- The rated reserve limits useful travel before the mathematical coil limits.


capacity =
    46 * 3600


secondsPerTurn =
    3600 * toFloat Gearing.barrel.input.n / toFloat Gearing.barrel.output.n


turns seconds =
    seconds / secondsPerTurn


type alias Spec =
    { youngsModulusGPa : Float
    , heightMm : Float
    , thicknessMm : Float
    , lengthMm : Float
    , barrelInnerDiameterMm : Float
    , arborDiameterMm : Float
    , trainEfficiency : Float
    , escapementEfficiency : Float
    }


type alias StateMetrics =
    { usableTurns : Float
    , currentTurns : Float
    , currentTorqueMNm : Float
    , escapeEnergyPerBeatNJ : Float
    , balanceEnergyPerBeatNJ : Float
    }



-- Fitted strip dimensions, not measured replacement stock.


thickness =
    0.17


coreRadius =
    1.65


phase =
    -0.36


estimated : Spec
estimated =
    { youngsModulusGPa = 200.0
    , heightMm = 1.34
    , thicknessMm = thickness
    , lengthMm = 440
    , barrelInnerDiameterMm = 15.42
    , arborDiameterMm = coreRadius * 2
    , trainEfficiency = 0.36
    , escapementEfficiency = 0.68
    }


barrelInnerRadiusMm : Spec -> Float
barrelInnerRadiusMm spec =
    spec.barrelInnerDiameterMm / 2


arborRadiusMm : Spec -> Float
arborRadiusMm spec =
    spec.arborDiameterMm / 2


{-| Cross-sectional second moment of area `I = h · t³ / 12` (in m⁴).
-}
secondMomentM4 : Spec -> Float
secondMomentM4 spec =
    let
        h =
            spec.heightMm * 1.0e-3

        t =
            spec.thicknessMm * 1.0e-3
    in
    h * (t ^ 3) / 12.0


type alias Pack =
    { turns : Float, inner : Float, pitch : Float, gap : Float, transfer : Float, span : Float, phase : Float }


eased value =
    let
        u =
            clamp 0 1 value
    in
    u * u * (3 - 2 * u)



-- The two ends stay at fixed radii. Solve the ribbon length integral
-- for the transfer point between the pack on the core and the pack at the wall.


packing seconds =
    let
        spec =
            estimated

        inner =
            arborRadiusMm spec + spec.thicknessMm / 2 + 0.017

        outer =
            barrelInnerRadiusMm spec - spec.thicknessMm / 2 - 0.03

        pitch =
            spec.thicknessMm + 0.015

        count =
            12 + turns seconds

        gap =
            outer - inner - count * pitch

        transfer =
            (outer * count - pitch * count * count / 2 - spec.lengthMm / (2 * pi)) / gap
    in
    Pack count inner pitch gap transfer 1.65 phase


nominal =
    packing 0


radiusAt pack n =
    pack.inner + n * pack.pitch + pack.gap * eased ((n - pack.transfer) / pack.span + 0.5)


{-| Turns packed tightly around the barrel arbor when fully wound.
-}
woundTurns : Spec -> Float
woundTurns spec =
    let
        ra =
            arborRadiusMm spec

        rOuter =
            sqrt (ra ^ 2 + spec.lengthMm * spec.thicknessMm / pi)
    in
    (rOuter - ra) / spec.thicknessMm


{-| Turns expanded tightly against the inner barrel wall when unwound.
-}
unwoundTurns : Spec -> Float
unwoundTurns spec =
    let
        rb =
            barrelInnerRadiusMm spec

        rInner =
            sqrt (max 0 (rb ^ 2 - spec.lengthMm * spec.thicknessMm / pi))
    in
    (rb - rInner) / spec.thicknessMm


totalTrainRatio =
    let
        ratio p =
            toFloat p.input.n / toFloat p.output.n
    in
    List.product (List.map ratio [ Gearing.barrel, Gearing.centre, Gearing.third, Gearing.fourth ])


{-| Nominal plateau torque `M = E · I · (2π · N_usable) / L` (in N·m).
-}
plateauTorqueNm : Spec -> Float
plateauTorqueNm spec =
    let
        ePa =
            spec.youngsModulusGPa * 1.0e9

        lM =
            spec.lengthMm * 1.0e-3

        nRaw =
            woundTurns spec - unwoundTurns spec
    in
    ePa * secondMomentM4 spec * (2 * pi * nRaw) / lM



-- Illustrative manual-wind torque, not a measured spring curve.


driveFactor seconds =
    let
        u =
            clamp 0 1 (seconds / capacity)
    in
    if u < 0.12 then
        0.94 * sqrt (u / 0.12)

    else
        0.94 + 0.08 * u + 0.16 * eased ((u - 0.8) / 0.2)


compute : Float -> StateMetrics
compute reserveSec =
    let
        spec =
            estimated

        torque =
            plateauTorqueNm spec * driveFactor reserveSec

        -- Escape wheel advances 12° (π / 15 rad) per beat (15 teeth, 2 beats/tooth)
        escapeEnergy =
            torque * spec.trainEfficiency / totalTrainRatio * (pi / 15.0)
    in
    { usableTurns = turns capacity
    , currentTurns = turns reserveSec
    , currentTorqueMNm = torque * 1000.0
    , escapeEnergyPerBeatNJ = escapeEnergy * 1.0e9
    , balanceEnergyPerBeatNJ = escapeEnergy * spec.escapementEfficiency * 1.0e9
    }
