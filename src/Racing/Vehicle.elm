module Racing.Vehicle exposing
    ( StatRatings
    , applyUpgrades
    , baseSpec
    , clampUpgrade
    , getUpgradeLevel
    , partTierLabel
    , setUpgradeLevel
    , statRatings
    , stepUpgradeLevel
    , upgradePresets
    , vehicleColors
    , vehicleSummary
    )

{-| Vehicle definitions (3 distinct classes) and the 4-part × 5-level upgrade system. -}

import Racing.Model
    exposing
        ( PartId(..)
        , Upgrades
        , VehicleId(..)
        , VehicleSpec
        , maxUpgradeLevel
        , stockUpgrades
        )


clampUpgrade : Int -> Int
clampUpgrade lvl =
    clamp 0 maxUpgradeLevel lvl


getUpgradeLevel : PartId -> Upgrades -> Int
getUpgradeLevel part u =
    case part of
        Engine ->
            u.engine

        Tires ->
            u.tires

        Brakes ->
            u.brakes

        Aero ->
            u.aero


setUpgradeLevel : PartId -> Int -> Upgrades -> Upgrades
setUpgradeLevel part raw u =
    let
        lvl =
            clampUpgrade raw
    in
    case part of
        Engine ->
            { u | engine = lvl }

        Tires ->
            { u | tires = lvl }

        Brakes ->
            { u | brakes = lvl }

        Aero ->
            { u | aero = lvl }


stepUpgradeLevel : PartId -> Int -> Upgrades -> Upgrades
stepUpgradeLevel part delta u =
    setUpgradeLevel part (getUpgradeLevel part u + delta) u


partTierLabel : Int -> String
partTierLabel lvl =
    case clampUpgrade lvl of
        0 ->
            "Stock"

        1 ->
            "Stage 1"

        2 ->
            "Stage 2"

        3 ->
            "Stage 3"

        4 ->
            "Stage 4"

        _ ->
            "Stage 5 (MAX)"


upgradePresets : List ( String, Upgrades )
upgradePresets =
    [ ( "Stock", stockUpgrades )
    , ( "Club (Lv 2)", { engine = 2, tires = 2, brakes = 2, aero = 2 } )
    , ( "Pro (Lv 4)", { engine = 4, tires = 4, brakes = 4, aero = 4 } )
    , ( "Maxed (Lv 5)", { engine = 5, tires = 5, brakes = 5, aero = 5 } )
    ]


vehicleSummary : VehicleId -> String
vehicleSummary vid =
    case vid of
        Kart125 ->
            "Featherweight & razor-sharp. Easiest to learn; rules tight hairpins."

        RallyTurbo ->
            "AWD gravel & curb specialist. Forgiving drifts and flies over grass & sand."

        GtCoupe ->
            "Heavy, planted touring coupe. Progressive RWD drift and strong mid-range pull."

        MuscleV8 ->
            "Brutal V8 torque & heavy chassis. Blistering straights, tail-happy in corners."

        FormulaV8 ->
            "High-downforce open-wheeler. Blistering speed & grip on asphalt; punished off-track."

        LmpProto ->
            "Endurance hyper-aero prototype. Highest top speed, carbon brakes & huge downforce."


vehicleColors : VehicleId -> ( String, String )
vehicleColors vid =
    case vid of
        Kart125 ->
            ( "#f97316", "#fff7ed" )

        RallyTurbo ->
            ( "#2563eb", "#facc15" )

        GtCoupe ->
            ( "#ef4444", "#fde047" )

        MuscleV8 ->
            ( "#16a34a", "#0f172a" )

        FormulaV8 ->
            ( "#38bdf8", "#f8fafc" )

        LmpProto ->
            ( "#f8fafc", "#10b981" )


{-| Base (Stock, all upgrades 0) physical characteristics for each of the 3 vehicles.
-}
baseSpec : VehicleId -> VehicleSpec
baseSpec vid =
    case vid of
        Kart125 ->
            { vehicleId = Kart125
            , name = "Kart 125"
            , tagline = "Easy & Agile Club Kart"
            , mass = 0.62
            , inertia = 0.58
            , engineForce = 185
            , maxSpeed = 265
            , reverseSpeed = 95
            , brakeForce = 350
            , lateralGrip = 395
            , handbrakeGrip = 175
            , tractionBuildRate = 1.55
            , tractionRecovery = 2.6
            , slideGripRatio = 0.56
            , throttleOversteer = 0.16
            , steerRate = 2.65
            , speedSteerFactor = 0.42
            , downforceGrip = 0.14
            , aeroDrag = 0.00055
            , curbStability = 0.80
            , offTrackPenalty = 0.80
            , length = 25
            , width = 15
            , hullOffset = 5.2
            , hullRadius = 7.2
            , restitution = 0.40
            }

        RallyTurbo ->
            { vehicleId = RallyTurbo
            , name = "Rally Turbo"
            , tagline = "AWD All-Surface Hatch"
            , mass = 1.02
            , inertia = 1.06
            , engineForce = 236
            , maxSpeed = 305
            , reverseSpeed = 105
            , brakeForce = 375
            , lateralGrip = 378
            , handbrakeGrip = 155
            , tractionBuildRate = 1.50
            , tractionRecovery = 2.75
            , slideGripRatio = 0.62
            , throttleOversteer = 0.19
            , steerRate = 2.55
            , speedSteerFactor = 0.42
            , downforceGrip = 0.22
            , aeroDrag = 0.00050
            , curbStability = 0.94
            , offTrackPenalty = 0.56
            , length = 30
            , width = 16.5
            , hullOffset = 7.0
            , hullRadius = 8.0
            , restitution = 0.35
            }

        GtCoupe ->
            { vehicleId = GtCoupe
            , name = "GT Coupe"
            , tagline = "Balanced Sports GT"
            , mass = 1.25
            , inertia = 1.38
            , engineForce = 225
            , maxSpeed = 315
            , reverseSpeed = 105
            , brakeForce = 355
            , lateralGrip = 345
            , handbrakeGrip = 145
            , tractionBuildRate = 1.95
            , tractionRecovery = 2.05
            , slideGripRatio = 0.46
            , throttleOversteer = 0.26
            , steerRate = 2.35
            , speedSteerFactor = 0.45
            , downforceGrip = 0.24
            , aeroDrag = 0.00046
            , curbStability = 0.86
            , offTrackPenalty = 0.88
            , length = 33
            , width = 17
            , hullOffset = 8.0
            , hullRadius = 8.2
            , restitution = 0.34
            }

        MuscleV8 ->
            { vehicleId = MuscleV8
            , name = "Muscle V8"
            , tagline = "Heavy Torque Bruiser"
            , mass = 1.48
            , inertia = 1.68
            , engineForce = 286
            , maxSpeed = 348
            , reverseSpeed = 105
            , brakeForce = 325
            , lateralGrip = 308
            , handbrakeGrip = 132
            , tractionBuildRate = 2.25
            , tractionRecovery = 1.80
            , slideGripRatio = 0.42
            , throttleOversteer = 0.34
            , steerRate = 2.18
            , speedSteerFactor = 0.48
            , downforceGrip = 0.16
            , aeroDrag = 0.00049
            , curbStability = 0.82
            , offTrackPenalty = 0.96
            , length = 35
            , width = 18
            , hullOffset = 8.6
            , hullRadius = 8.6
            , restitution = 0.30
            }

        FormulaV8 ->
            { vehicleId = FormulaV8
            , name = "Formula V8"
            , tagline = "High-Downforce Racer"
            , mass = 0.88
            , inertia = 0.94
            , engineForce = 268
            , maxSpeed = 370
            , reverseSpeed = 115
            , brakeForce = 445
            , lateralGrip = 350
            , handbrakeGrip = 160
            , tractionBuildRate = 1.85
            , tractionRecovery = 2.25
            , slideGripRatio = 0.44
            , throttleOversteer = 0.24
            , steerRate = 2.55
            , speedSteerFactor = 0.40
            , downforceGrip = 0.62
            , aeroDrag = 0.00040
            , curbStability = 0.70
            , offTrackPenalty = 1.30
            , length = 36
            , width = 18
            , hullOffset = 9.0
            , hullRadius = 8.4
            , restitution = 0.36
            }

        LmpProto ->
            { vehicleId = LmpProto
            , name = "LMP Proto"
            , tagline = "Endurance Hyper-Aero"
            , mass = 0.96
            , inertia = 1.05
            , engineForce = 285
            , maxSpeed = 395
            , reverseSpeed = 120
            , brakeForce = 475
            , lateralGrip = 372
            , handbrakeGrip = 168
            , tractionBuildRate = 1.70
            , tractionRecovery = 2.35
            , slideGripRatio = 0.48
            , throttleOversteer = 0.21
            , steerRate = 2.50
            , speedSteerFactor = 0.38
            , downforceGrip = 0.74
            , aeroDrag = 0.00035
            , curbStability = 0.78
            , offTrackPenalty = 1.36
            , length = 37
            , width = 18.5
            , hullOffset = 9.2
            , hullRadius = 8.6
            , restitution = 0.34
            }


{-| Compute effective vehicle physics parameters given its base vehicle and 4 upgrade levels (0..5).
Stock (0) vehicles are calm, predictable, and beginner-friendly; upgrading parts
scales them progressively into fast, high-grip race machines.
-}
applyUpgrades : VehicleId -> Upgrades -> VehicleSpec
applyUpgrades vid rawUpgrades =
    let
        base =
            baseSpec vid

        eng =
            toFloat (clampUpgrade rawUpgrades.engine)

        tir =
            toFloat (clampUpgrade rawUpgrades.tires)

        brk =
            toFloat (clampUpgrade rawUpgrades.brakes)

        aer =
            toFloat (clampUpgrade rawUpgrades.aero)
    in
    { base
        | engineForce = base.engineForce * (1.0 + 0.095 * eng)
        , maxSpeed = base.maxSpeed * (1.0 + 0.072 * eng)
        , lateralGrip = base.lateralGrip * (1.0 + 0.082 * tir)
        , handbrakeGrip = base.handbrakeGrip * (1.0 + 0.045 * tir)
        , tractionBuildRate = base.tractionBuildRate * (1.0 - 0.065 * tir) * (1.0 - 0.04 * aer)
        , tractionRecovery = base.tractionRecovery * (1.0 + 0.09 * tir)
        , slideGripRatio = min 0.78 (base.slideGripRatio + 0.025 * tir + 0.015 * aer)
        , throttleOversteer = max 0.08 (base.throttleOversteer * (1.0 - 0.055 * tir))
        , offTrackPenalty = max 0.55 (base.offTrackPenalty * (1.0 - 0.04 * tir))
        , brakeForce = base.brakeForce * (1.0 + 0.085 * brk)
        , steerRate = base.steerRate * (1.0 + 0.045 * aer)
        , downforceGrip = base.downforceGrip * (1.0 + 0.16 * aer)
        , aeroDrag = base.aeroDrag * (1.0 - 0.04 * aer)
        , curbStability = min 0.98 (base.curbStability + 0.045 * aer)
    }


{-| Normalized 0..100 ratings for displaying vehicle stats cleanly in the garage UI.
-}
type alias StatRatings =
    { topSpeed : Int
    , accel : Int
    , grip : Int
    , brakes : Int
    , handling : Int
    , topSpeedKmh : Int
    }


statRatings : VehicleSpec -> StatRatings
statRatings spec =
    let
        norm lo hi v =
            round (clamp 0 100 (((v - lo) / (hi - lo)) * 100.0))

        accelRatio =
            spec.engineForce / (0.65 + 0.35 * spec.mass)

        gripScore =
            spec.lateralGrip + spec.downforceGrip * 210.0

        handlingScore =
            spec.steerRate * 115.0 + spec.curbStability * 85.0 - spec.mass * 42.0
    in
    { topSpeed = norm 220 555 spec.maxSpeed
    , accel = norm 160 470 accelRatio
    , grip = norm 310 830 gripScore
    , brakes = norm 290 700 spec.brakeForce
    , handling = norm 215 430 handlingScore
    , topSpeedKmh = round (spec.maxSpeed * 0.48)
    }
