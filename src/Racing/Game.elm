module Racing.Game exposing
    ( fixedDt
    , formatTime
    , humanCar
    , init
    , keysToInput
    , playerPosition
    , standings
    , startRace
    , stepFixed
    , update
    )

{-| Pure game orchestration layer: setup screen state, countdown, fixed-timestep
race simulation, AI/player dispatching, skidmark & particle lifecycle, camera
tracking, and standings.

Zero browser/DOM imports — compiles cleanly to portable `.elmbc` bytecode for
Android ART as well as to JavaScript for the browser frontend.

-}

import Racing.Ai as Ai
import Racing.Model
    exposing
        ( AiProfile
        , CameraMode(..)
        , Car
        , ControlInput
        , Difficulty(..)
        , DriverKind(..)
        , KeyState
        , Model
        , Msg(..)
        , Particle
        , RacePhase(..)
        , Screen(..)
        , SkidMark
        , Surface(..)
        , TrackId(..)
        , Upgrades
        , Vec2
        , VehicleId(..)
        , emptyKeyState
        , opponentCount
        , stockUpgrades
        )
import Racing.Physics as Physics
import Racing.Track as Track
import Racing.Vehicle as Vehicle


fixedDt : Float
fixedDt =
    1.0 / 60.0


maxSkidMarks : Int
maxSkidMarks =
    130


maxParticles : Int
maxParticles =
    44


init : Model
init =
    let
        initialTrack =
            Track.getTrack ApexCircuit
    in
    { screen = SetupScreen
    , selectedTrack = ApexCircuit
    , selectedVehicle = Kart125
    , upgrades = stockUpgrades
    , totalLaps = 3
    , difficulty = Easy
    , track = initialTrack
    , phase = Countdown 3.0
    , raceTime = 0.0
    , paused = False
    , cameraMode = FollowCam
    , cameraPos = { x = 680, y = 450 }
    , showTouchControls = False
    , keys = emptyKeyState
    , cars = []
    , skidMarks = []
    , particles = []
    , accumulator = 0.0
    , smoothDt = fixedDt
    , fps = 60
    , stepCount = 0
    }


update : Msg -> Model -> Model
update msg model =
    case msg of
        SelectTrack tid ->
            { model
                | selectedTrack = tid
                , track = Track.getTrack tid
            }

        SelectVehicle vid ->
            { model | selectedVehicle = vid }

        SetUpgrade part lvl ->
            { model | upgrades = Vehicle.setUpgradeLevel part lvl model.upgrades }

        StepUpgrade part delta ->
            { model | upgrades = Vehicle.stepUpgradeLevel part delta model.upgrades }

        ApplyUpgradePreset preset ->
            { model | upgrades = preset }

        SetLaps laps ->
            { model | totalLaps = clamp 1 10 laps }

        SetDifficulty diff ->
            { model | difficulty = diff }

        StartRace ->
            startRace model

        RestartRace ->
            startRace model

        BackToSetup ->
            { model
                | screen = SetupScreen
                , paused = False
                , keys = emptyKeyState
            }

        TogglePause ->
            if model.screen == RaceScreen && model.phase /= Finished then
                { model | paused = not model.paused, keys = emptyKeyState }

            else
                model

        ToggleCamera ->
            { model
                | cameraMode =
                    case model.cameraMode of
                        FollowCam ->
                            OverviewCam

                        OverviewCam ->
                            FollowCam
            }

        ToggleTouchControls ->
            { model | showTouchControls = not model.showTouchControls }

        KeyDown key ->
            handleKeyDown key model

        KeyUp key ->
            { model | keys = updateKey False key model.keys }

        TouchControl ctrl active ->
            { model | keys = updateTouchControl active ctrl model.keys }

        ReleaseAllKeys ->
            { model | keys = emptyKeyState }

        Frame deltaMs ->
            if model.screen /= RaceScreen || model.paused then
                model

            else
                let
                    -- Clamp frame delta and smooth 1ms Date.now() quantization jitter
                    -- so every requestAnimationFrame produces uniform, judder-free motion.
                    rawDt =
                        clamp 0.004 0.036 (deltaMs / 1000.0)

                    emaDt =
                        model.smoothDt * 0.82 + rawDt * 0.18

                    stepDt =
                        if abs (rawDt - model.smoothDt) < 0.0045 then
                            emaDt

                        else
                            rawDt

                    input =
                        keysToInput model.keys

                    steppedModel =
                        if stepDt > 0.022 then
                            let
                                half =
                                    stepDt * 0.5
                            in
                            model
                                |> stepFixed half input
                                |> stepFixed half input

                        else
                            stepFixed stepDt input model

                    nextFps =
                        round (1.0 / max 0.004 emaDt)
                in
                { steppedModel
                    | smoothDt = emaDt
                    , fps = nextFps
                }


{-| Advance the simulation by one deterministic fixed timestep `dt` (seconds)
using the supplied human `ControlInput`. Ideal for unit tests and native hosts.
-}
stepFixed : Float -> ControlInput -> Model -> Model
stepFixed dt humanInput model =
    case model.phase of
        Countdown remaining ->
            let
                nextRem =
                    remaining - dt

                nextCam =
                    updateCamera dt model.cameraPos model.cars
            in
            if nextRem <= 0 then
                { model
                    | phase = Racing
                    , cameraPos = nextCam
                }

            else
                { model
                    | phase = Countdown nextRem
                    , cameraPos = nextCam
                }

        Racing ->
            let
                nextRaceTime =
                    model.raceTime + dt

                controlFor q car =
                    case car.driver of
                        Human ->
                            if car.finished then
                                Ai.computeInputWithQuery model.track q model.cars { skill = 0.5, aggression = 0.2, lineOffset = 0, difficulty = Easy } car

                            else
                                humanInput

                        AiDriver profile ->
                            Ai.computeInputWithQuery model.track q model.cars profile car

                phys =
                    Physics.stepWorldWithQuery dt model.totalLaps model.stepCount model.track controlFor model.cars

                -- Stamp finishTime for any car that just finished on this tick
                carsWithFinish =
                    List.map
                        (\c ->
                            if c.finished && c.finishTime == Nothing then
                                { c | finishTime = Just nextRaceTime }

                            else
                                c
                        )
                        phys.cars

                humanDone =
                    carsWithFinish
                        |> List.filter (\c -> c.driver == Human)
                        |> List.all .finished

                nextPhase =
                    if humanDone then
                        Finished

                    else
                        Racing

                agedSkids =
                    (phys.newSkids ++ model.skidMarks)
                        |> List.filterMap
                            (\s ->
                                let
                                    a =
                                        s.age + dt
                                in
                                if a > 8.0 then
                                    Nothing

                                else
                                    Just { s | age = a }
                            )
                        |> List.take maxSkidMarks

                agedParticles =
                    (phys.newParticles ++ model.particles)
                        |> List.filterMap
                            (\p ->
                                let
                                    nextLife =
                                        p.life - dt
                                in
                                if nextLife <= 0 then
                                    Nothing

                                else
                                    Just
                                        { p
                                            | x = p.x + p.vx * dt
                                            , y = p.y + p.vy * dt
                                            , vx = p.vx * 0.94
                                            , vy = p.vy * 0.94
                                            , life = nextLife
                                        }
                            )
                        |> List.take maxParticles

                nextCam =
                    updateCamera dt model.cameraPos carsWithFinish
            in
            { model
                | cars = carsWithFinish
                , raceTime = nextRaceTime
                , phase = nextPhase
                , skidMarks = agedSkids
                , particles = agedParticles
                , cameraPos = nextCam
                , stepCount = model.stepCount + 1
            }

        Finished ->
            -- Keep cooldown particles fading smoothly after finish
            let
                agedParticles =
                    model.particles
                        |> List.filterMap
                            (\p ->
                                let
                                    nextLife =
                                        p.life - dt
                                in
                                if nextLife <= 0 then
                                    Nothing

                                else
                                    Just
                                        { p
                                            | x = p.x + p.vx * dt
                                            , y = p.y + p.vy * dt
                                            , life = nextLife
                                        }
                            )
            in
            { model | particles = agedParticles }


updateCamera : Float -> Vec2 -> List Car -> Vec2
updateCamera dt currentCam cars =
    case List.filter (\c -> c.driver == Human) cars of
        player :: _ ->
            -- Lead camera slightly ahead of velocity vector so upcoming corners are visible
            let
                targetX =
                    player.pos.x + player.vel.x * 0.24

                targetY =
                    player.pos.y + player.vel.y * 0.24

                alpha =
                    min 1.0 (dt * 7.5)
            in
            { x = currentCam.x + (targetX - currentCam.x) * alpha
            , y = currentCam.y + (targetY - currentCam.y) * alpha
            }

        [] ->
            currentCam


startRace : Model -> Model
startRace model =
    let
        track =
            if model.track.id == model.selectedTrack then
                model.track

            else
                Track.getTrack model.selectedTrack

        totalCars =
            1 + opponentCount

        grid =
            Track.startingGrid track totalCars

        aiEntries =
            aiRosterFor model.difficulty

        ( playerColor, playerAccent ) =
            Vehicle.vehicleColors model.selectedVehicle

        makeAiCar idx entry slot =
            let
                spec =
                    Vehicle.applyUpgrades model.selectedVehicle entry.upgrades

                initProgress =
                    slot.trackDist - track.totalLength
            in
            { id = idx + 1
            , name = entry.name
            , color = entry.color
            , accentColor = entry.accent
            , vehicleId = model.selectedVehicle
            , upgrades = entry.upgrades
            , spec = spec
            , driver = AiDriver entry.profile
            , pos = slot.pos
            , vel = { x = 0, y = 0 }
            , angle = slot.angle
            , angVel = 0
            , steerAngle = 0
            , surface = Asphalt
            , slipRatio = 0
            , tireLoad = 0
            , speed = 0
            , braking = False
            , throttling = False
            , lap = 1
            , checkpoint = -1
            , trackDist = slot.trackDist
            , totalProgress = initProgress
            , currentLapTime = 0
            , bestLapTime = Nothing
            , finishTime = Nothing
            , finished = False
            , collisionsCount = 0
            , impactFlash = 0
            }

        makePlayerCar slot =
            let
                spec =
                    Vehicle.applyUpgrades model.selectedVehicle model.upgrades

                initProgress =
                    slot.trackDist - track.totalLength
            in
            { id = 0
            , name = "YOU"
            , color = playerColor
            , accentColor = playerAccent
            , vehicleId = model.selectedVehicle
            , upgrades = model.upgrades
            , spec = spec
            , driver = Human
            , pos = slot.pos
            , vel = { x = 0, y = 0 }
            , angle = slot.angle
            , angVel = 0
            , steerAngle = 0
            , surface = Asphalt
            , slipRatio = 0
            , tireLoad = 0
            , speed = 0
            , braking = False
            , throttling = False
            , lap = 1
            , checkpoint = -1
            , trackDist = slot.trackDist
            , totalProgress = initProgress
            , currentLapTime = 0
            , bestLapTime = Nothing
            , finishTime = Nothing
            , finished = False
            , collisionsCount = 0
            , impactFlash = 0
            }

        aiSlots =
            List.take opponentCount grid

        playerSlot =
            grid
                |> List.drop opponentCount
                |> List.head
                |> Maybe.withDefault { pos = { x = 500, y = 200 }, angle = 0, trackDist = 0 }

        aiCars =
            List.map3 makeAiCar (List.range 0 (opponentCount - 1)) aiEntries aiSlots

        playerCar =
            makePlayerCar playerSlot
    in
    { model
        | screen = RaceScreen
        , track = track
        , phase = Countdown 3.0
        , raceTime = 0.0
        , paused = False
        , keys = emptyKeyState
        , cars = playerCar :: aiCars
        , cameraPos = playerCar.pos
        , skidMarks = []
        , particles = []
        , accumulator = 0.0
        , smoothDt = fixedDt
        , fps = 60
        , stepCount = 0
    }


type alias AiRosterEntry =
    { name : String
    , color : String
    , accent : String
    , upgrades : Upgrades
    , profile : AiProfile
    }


{-| Build the 7-opponent AI grid tailored to Easy, Medium, or Hard difficulty.
Easy preserves the original approachable baseline; Medium and Hard scale up both
driver skill/racing craft and opponent upgrade stages.
-}
aiRosterFor : Difficulty -> List AiRosterEntry
aiRosterFor diff =
    let
        scaleUpgrade bonus lvl =
            Vehicle.clampUpgrade (lvl + bonus)

        scaleUpgrades bonus u =
            { engine = scaleUpgrade bonus u.engine
            , tires = scaleUpgrade bonus u.tires
            , brakes = scaleUpgrade bonus u.brakes
            , aero = scaleUpgrade bonus u.aero
            }

        tune entry =
            case diff of
                Easy ->
                    entry

                Medium ->
                    let
                        p =
                            entry.profile
                    in
                    { entry
                        | upgrades = scaleUpgrades 1 entry.upgrades
                        , profile =
                            { p
                                | skill = min 0.99 (p.skill + 0.08)
                                , aggression = min 0.85 (p.aggression + 0.14)
                                , difficulty = Medium
                            }
                    }

                Hard ->
                    let
                        p =
                            entry.profile
                    in
                    { entry
                        | upgrades = scaleUpgrades 3 entry.upgrades
                        , profile =
                            { p
                                | skill = min 1.0 (p.skill + 0.14)
                                , aggression = min 0.96 (p.aggression + 0.25)
                                , difficulty = Hard
                            }
                    }
    in
    List.map tune easyAiRoster


easyAiRoster : List AiRosterEntry
easyAiRoster =
    [ { name = "V. Rossi"
      , color = "#a855f7"
      , accent = "#f5d0fe"
      , upgrades = { engine = 2, tires = 2, brakes = 2, aero = 2 }
      , profile = { skill = 0.94, aggression = 0.65, lineOffset = -10.0, difficulty = Easy }
      }
    , { name = "K. Sato"
      , color = "#10b981"
      , accent = "#d1fae5"
      , upgrades = { engine = 1, tires = 2, brakes = 1, aero = 1 }
      , profile = { skill = 0.91, aggression = 0.55, lineOffset = 10.0, difficulty = Easy }
      }
    , { name = "M. Weber"
      , color = "#eab308"
      , accent = "#fef9c3"
      , upgrades = { engine = 1, tires = 1, brakes = 1, aero = 1 }
      , profile = { skill = 0.88, aggression = 0.5, lineOffset = -5.0, difficulty = Easy }
      }
    , { name = "E. Silva"
      , color = "#ec4899"
      , accent = "#fce7f3"
      , upgrades = { engine = 0, tires = 1, brakes = 1, aero = 0 }
      , profile = { skill = 0.85, aggression = 0.45, lineOffset = 12.0, difficulty = Easy }
      }
    , { name = "T. Novak"
      , color = "#06b6d4"
      , accent = "#cffafe"
      , upgrades = stockUpgrades
      , profile = { skill = 0.82, aggression = 0.4, lineOffset = -12.0, difficulty = Easy }
      }
    , { name = "L. Moreau"
      , color = "#84cc16"
      , accent = "#ecfccb"
      , upgrades = stockUpgrades
      , profile = { skill = 0.79, aggression = 0.35, lineOffset = 6.0, difficulty = Easy }
      }
    , { name = "D. Conti"
      , color = "#f43f5e"
      , accent = "#ffe4e6"
      , upgrades = stockUpgrades
      , profile = { skill = 0.76, aggression = 0.3, lineOffset = -2.0, difficulty = Easy }
      }
    ]


handleKeyDown : String -> Model -> Model
handleKeyDown key model =
    case model.screen of
        SetupScreen ->
            if key == "Enter" then
                startRace model

            else
                model

        RaceScreen ->
            case key of
                "p" ->
                    update TogglePause model

                "P" ->
                    update TogglePause model

                "c" ->
                    update ToggleCamera model

                "C" ->
                    update ToggleCamera model

                "r" ->
                    startRace model

                "R" ->
                    startRace model

                "Escape" ->
                    update BackToSetup model

                _ ->
                    { model | keys = updateKey True key model.keys }


updateKey : Bool -> String -> KeyState -> KeyState
updateKey pressed key ks =
    case key of
        "ArrowUp" ->
            { ks | up = pressed }

        "w" ->
            { ks | up = pressed }

        "W" ->
            { ks | up = pressed }

        "ArrowDown" ->
            { ks | down = pressed }

        "s" ->
            { ks | down = pressed }

        "S" ->
            { ks | down = pressed }

        "ArrowLeft" ->
            { ks | left = pressed }

        "a" ->
            { ks | left = pressed }

        "A" ->
            { ks | left = pressed }

        "ArrowRight" ->
            { ks | right = pressed }

        "d" ->
            { ks | right = pressed }

        "D" ->
            { ks | right = pressed }

        " " ->
            { ks | handbrake = pressed }

        _ ->
            ks


updateTouchControl : Bool -> String -> KeyState -> KeyState
updateTouchControl active ctrl ks =
    case ctrl of
        "gas" ->
            { ks | up = active }

        "brake" ->
            { ks | down = active }

        "left" ->
            { ks | left = active }

        "right" ->
            { ks | right = active }

        "drift" ->
            { ks | handbrake = active }

        _ ->
            ks


keysToInput : KeyState -> ControlInput
keysToInput ks =
    let
        steer =
            (if ks.right then
                1.0

             else
                0.0
            )
                - (if ks.left then
                    1.0

                   else
                    0.0
                  )
    in
    { throttle =
        if ks.up then
            1.0

        else
            0.0
    , brake =
        if ks.down then
            1.0

        else
            0.0
    , steer = steer
    , handbrake = ks.handbrake
    }


humanCar : Model -> Maybe Car
humanCar model =
    model.cars
        |> List.filter (\c -> c.driver == Human)
        |> List.head


{-| Race standings ordered from 1st to last.
Finished cars always rank ahead of unfinished cars, ordered by lowest finishTime.
-}
standings : List Car -> List Car
standings cars =
    let
        sortKey c =
            case c.finishTime of
                Just t ->
                    ( 0, t )

                Nothing ->
                    ( 1, -c.totalProgress )
    in
    List.sortBy sortKey cars


playerPosition : Model -> Int
playerPosition model =
    standings model.cars
        |> List.indexedMap (\i c -> ( i + 1, c.driver == Human ))
        |> List.filter Tuple.second
        |> List.head
        |> Maybe.map Tuple.first
        |> Maybe.withDefault 1


{-| Format seconds into retro motorsport stopwatch string: `M:SS.cc`.
-}
formatTime : Float -> String
formatTime secs =
    let
        clamped =
            max 0 secs

        totalCentis =
            floor (clamped * 100.0)

        mins =
            totalCentis // 6000

        remAfterMins =
            modBy 6000 totalCentis

        s =
            remAfterMins // 100

        cs =
            modBy 100 remAfterMins

        pad2 n =
            if n < 10 then
                "0" ++ String.fromInt n

            else
                String.fromInt n
    in
    String.fromInt mins ++ ":" ++ pad2 s ++ "." ++ pad2 cs
