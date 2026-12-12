module RacingTest exposing (suite)

{-| Pure-Elm test suite verifying vehicles, 4×5 upgrades, 3 tracks, surface
physics (asphalt vs grass vs sand vs curb), barrier collisions, car-to-car
mass-weighted collisions, AI driving, and race orchestration.
-}

import Expect
import Racing.Ai as Ai
import Racing.Game as Game
import Racing.Model
    exposing
        ( Car
        , ControlInput
        , Difficulty(..)
        , DriverKind(..)
        , PartId(..)
        , RacePhase(..)
        , Screen(..)
        , Surface(..)
        , Track
        , TrackId(..)
        , VehicleId(..)
        , allDifficulties
        , allParts
        , allTracks
        , allVehicles
        , maxUpgradeLevel
        , neutralInput
        , opponentCount
        , stockUpgrades
        )
import Racing.Physics as Physics
import Racing.Track as Track
import Racing.Vehicle as Vehicle
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "elm-racing"
        [ vehicleAndUpgradeTests ()
        , trackGeometryTests ()
        , surfacePhysicsTests ()
        , collisionTests ()
        , raceAndAiTests ()
        ]



-- VEHICLES & UPGRADES ---------------------------------------------------------


vehicleAndUpgradeTests : () -> Test
vehicleAndUpgradeTests _ =
    describe "Vehicles and 4x5 upgrades"
        [ test "defines 6 distinct vehicles, 6 tracks, 4x5 upgrades, 7 opponents, and 3 AI difficulties" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal 6 (List.length allVehicles)
                    , \_ -> Expect.equal 4 (List.length allParts)
                    , \_ -> Expect.equal 5 maxUpgradeLevel
                    , \_ -> Expect.equal 6 (List.length allTracks)
                    , \_ -> Expect.equal 7 opponentCount
                    , \_ -> Expect.equal 3 (List.length allDifficulties)
                    ]
                    ()
        , test "each vehicle has distinct base physics characteristics" <|
            \_ ->
                let
                    kart =
                        Vehicle.baseSpec Kart125

                    rally =
                        Vehicle.baseSpec RallyTurbo

                    gt =
                        Vehicle.baseSpec GtCoupe

                    muscle =
                        Vehicle.baseSpec MuscleV8

                    f1 =
                        Vehicle.baseSpec FormulaV8

                    lmp =
                        Vehicle.baseSpec LmpProto
                in
                Expect.all
                    [ \_ -> Expect.greaterThan f1.maxSpeed lmp.maxSpeed
                    , \_ -> Expect.greaterThan gt.maxSpeed f1.maxSpeed
                    , \_ -> Expect.greaterThan kart.maxSpeed gt.maxSpeed
                    , \_ -> Expect.lessThan gt.mass kart.mass
                    , \_ -> Expect.greaterThan gt.mass muscle.mass
                    , \_ -> Expect.greaterThan gt.throttleOversteer muscle.throttleOversteer
                    , \_ -> Expect.lessThan kart.offTrackPenalty rally.offTrackPenalty
                    , \_ -> Expect.greaterThan f1.downforceGrip lmp.downforceGrip
                    , \_ -> Expect.greaterThan gt.steerRate kart.steerRate
                    ]
                    ()
        , test "engine, tires, brakes, and aero upgrades improve their stats across 5 levels" <|
            \_ ->
                let
                    s0 =
                        Vehicle.applyUpgrades GtCoupe stockUpgrades

                    sEng =
                        Vehicle.applyUpgrades GtCoupe { stockUpgrades | engine = 5 }

                    sTir =
                        Vehicle.applyUpgrades GtCoupe { stockUpgrades | tires = 5 }

                    sBrk =
                        Vehicle.applyUpgrades GtCoupe { stockUpgrades | brakes = 5 }

                    sAer =
                        Vehicle.applyUpgrades GtCoupe { stockUpgrades | aero = 5 }
                in
                Expect.all
                    [ \_ -> Expect.greaterThan s0.maxSpeed sEng.maxSpeed
                    , \_ -> Expect.greaterThan s0.engineForce sEng.engineForce
                    , \_ -> Expect.greaterThan s0.lateralGrip sTir.lateralGrip
                    , \_ -> Expect.greaterThan s0.brakeForce sBrk.brakeForce
                    , \_ -> Expect.greaterThan s0.steerRate sAer.steerRate
                    , \_ -> Expect.greaterThan s0.downforceGrip sAer.downforceGrip
                    , \_ -> Expect.greaterThan s0.curbStability sAer.curbStability
                    ]
                    ()
        , test "upgrade levels clamp cleanly to 0..5" <|
            \_ ->
                let
                    uHigh =
                        Vehicle.setUpgradeLevel Engine 99 stockUpgrades

                    uLow =
                        Vehicle.setUpgradeLevel Brakes -4 stockUpgrades
                in
                Expect.all
                    [ \_ -> Expect.equal 5 uHigh.engine
                    , \_ -> Expect.equal 0 uLow.brakes
                    ]
                    ()
        ]



-- TRACKS & SURFACES -----------------------------------------------------------


trackGeometryTests : () -> Test
trackGeometryTests _ =
    describe "Track geometry and surface classification"
        [ test "all 6 tracks have closed segments, curbs, sand traps, scenery, and valid starting grids" <|
            \_ ->
                let
                    checkTrack tid =
                        let
                            tr =
                                Track.getTrack tid

                            grid =
                                Track.startingGrid tr (1 + opponentCount)

                            allOnAsphalt =
                                List.length grid == 8 && List.all (\slot -> Track.surfaceAt tr slot.pos == Asphalt) grid

                            allSandTrapsActive =
                                List.all
                                    (\trap ->
                                        Track.surfaceAt tr
                                            { x = (trap.x1 + trap.x2) * 0.5
                                            , y = (trap.y1 + trap.y2) * 0.5
                                            }
                                            == Sand
                                    )
                                    tr.sandTraps

                            hasCurbs =
                                List.any .hasCurb tr.segments

                            hasScenery =
                                List.length tr.scenery >= 6
                        in
                        tr.totalLength > 1500.0 && allOnAsphalt && allSandTrapsActive && hasCurbs && hasScenery && not (List.isEmpty tr.sandTraps)
                in
                Expect.equal True (List.all checkTrack allTracks)
        , test "non-adjacent asphalt segments never overlap on any of the 6 tracks" <|
            \_ ->
                let
                    noOverlap tid =
                        let
                            tr =
                                Track.getTrack tid

                            segs =
                                tr.segments

                            n =
                                List.length segs

                            minClearance =
                                tr.roadHalfWidth * 2.0 + 6.0

                            indexDist a b =
                                let
                                    d =
                                        abs (a - b)
                                in
                                min d (n - d)

                            segMid s =
                                { x = (s.p0.x + s.p1.x) * 0.5, y = (s.p0.y + s.p1.y) * 0.5 }

                            pairOk s1 s2 =
                                if indexDist s1.index s2.index <= 6 then
                                    True

                                else
                                    let
                                        m1 =
                                            segMid s1

                                        m2 =
                                            segMid s2

                                        dx =
                                            m1.x - m2.x

                                        dy =
                                            m1.y - m2.y
                                    in
                                    sqrt (dx * dx + dy * dy) >= minClearance
                        in
                        List.all (\s1 -> List.all (pairOk s1) segs) segs
                in
                Expect.equal True (List.all noOverlap allTracks)
        , test "surfaceAt distinguishes Asphalt, Curb, Grass, Sand, and Barrier" <|
            \_ ->
                let
                    tr =
                        Track.getTrack ApexCircuit

                    straightSample =
                        Track.pointAtDist tr 60.0

                    asphaltPt =
                        straightSample.pos

                    grassPt =
                        { x = straightSample.pos.x + straightSample.normal.x * (tr.roadHalfWidth + 24.0)
                        , y = straightSample.pos.y + straightSample.normal.y * (tr.roadHalfWidth + 24.0)
                        }

                    barrierPt =
                        { x = straightSample.pos.x + straightSample.normal.x * (tr.barrierDist + 10.0)
                        , y = straightSample.pos.y + straightSample.normal.y * (tr.barrierDist + 10.0)
                        }

                    sandPt =
                        case tr.sandTraps of
                            trap :: _ ->
                                { x = (trap.x1 + trap.x2) * 0.5
                                , y = (trap.y1 + trap.y2) * 0.5
                                }

                            [] ->
                                { x = 0, y = 0 }

                    curbSurf =
                        tr.segments
                            |> List.filter .hasCurb
                            |> List.head
                            |> Maybe.map
                                (\seg ->
                                    let
                                        midX =
                                            (seg.p0.x + seg.p1.x) * 0.5

                                        midY =
                                            (seg.p0.y + seg.p1.y) * 0.5

                                        offset =
                                            tr.roadHalfWidth + tr.curbWidth * 0.5
                                    in
                                    Track.surfaceAt tr { x = midX + seg.nx * offset, y = midY + seg.ny * offset }
                                )
                in
                Expect.all
                    [ \_ -> Expect.equal Asphalt (Track.surfaceAt tr asphaltPt)
                    , \_ -> Expect.equal Grass (Track.surfaceAt tr grassPt)
                    , \_ -> Expect.equal Barrier (Track.surfaceAt tr barrierPt)
                    , \_ -> Expect.equal Sand (Track.surfaceAt tr sandPt)
                    , \_ -> Expect.equal (Just Curb) curbSurf
                    ]
                    ()
        ]



-- SURFACE & VEHICLE PHYSICS ---------------------------------------------------


surfacePhysicsTests : () -> Test
surfacePhysicsTests _ =
    describe "Surface and vehicle physics"
        [ test "asphalt is faster than grass, and grass is faster than sand" <|
            \_ ->
                let
                    tr =
                        Track.getTrack SunsetSpeedway

                    straight =
                        Track.pointAtDist tr 50.0

                    gasInput =
                        { neutralInput | throttle = 1.0 }

                    -- Measure speed after 35 fixed steps starting from rest on each surface
                    runSteps n car =
                        if n <= 0 then
                            car

                        else
                            let
                                next =
                                    (Physics.stepCar Game.fixedDt 3 n tr gasInput car).car
                            in
                            runSteps (n - 1) next

                    asphaltCar =
                        makeTestCar GtCoupe stockUpgrades straight.pos (atan2 straight.tangent.y straight.tangent.x)
                            |> runSteps 35

                    grassPos =
                        { x = straight.pos.x + straight.normal.x * (tr.roadHalfWidth + 24.0)
                        , y = straight.pos.y + straight.normal.y * (tr.roadHalfWidth + 24.0)
                        }

                    grassCar =
                        makeTestCar GtCoupe stockUpgrades grassPos (atan2 straight.tangent.y straight.tangent.x)
                            |> runSteps 35

                    sandTrap =
                        tr.sandTraps
                            |> List.head
                            |> Maybe.withDefault { x1 = 0, y1 = 0, x2 = 10, y2 = 0, radius = 40 }

                    sandPos =
                        { x = (sandTrap.x1 + sandTrap.x2) * 0.5
                        , y = (sandTrap.y1 + sandTrap.y2) * 0.5
                        }

                    sandAng =
                        atan2 (sandTrap.y2 - sandTrap.y1) (sandTrap.x2 - sandTrap.x1)

                    sandCar =
                        makeTestCar GtCoupe stockUpgrades sandPos sandAng
                            |> runSteps 35
                in
                Expect.all
                    [ \_ -> Expect.greaterThan grassCar.speed asphaltCar.speed
                    , \_ -> Expect.greaterThan sandCar.speed grassCar.speed
                    ]
                    ()
        , test "engine upgrades measurably increase acceleration and braking upgrades shorten stops" <|
            \_ ->
                let
                    tr =
                        Track.getTrack SunsetSpeedway

                    straight =
                        Track.pointAtDist tr 40.0

                    ang =
                        atan2 straight.tangent.y straight.tangent.x

                    gas =
                        { neutralInput | throttle = 1.0 }

                    brake =
                        { neutralInput | brake = 1.0 }

                    stepN n inp c =
                        if n <= 0 then
                            c

                        else
                            stepN (n - 1) inp (Physics.stepCar Game.fixedDt 3 n tr inp c).car

                    stockAccel =
                        makeTestCar Kart125 stockUpgrades straight.pos ang |> stepN 40 gas

                    upgAccel =
                        makeTestCar Kart125 { stockUpgrades | engine = 5 } straight.pos ang |> stepN 40 gas

                    fastVel =
                        { x = cos ang * 300.0, y = sin ang * 300.0 }

                    baseFast =
                        makeTestCar GtCoupe stockUpgrades straight.pos ang

                    stockBrake =
                        { baseFast | vel = fastVel, speed = 300.0 } |> stepN 18 brake

                    upgBase =
                        makeTestCar GtCoupe { stockUpgrades | brakes = 5 } straight.pos ang

                    upgBrake =
                        { upgBase | vel = fastVel, speed = 300.0 } |> stepN 18 brake
                in
                Expect.all
                    [ \_ -> Expect.greaterThan stockAccel.speed upgAccel.speed
                    , \_ -> Expect.lessThan stockBrake.speed upgBrake.speed
                    ]
                    ()
        , test "stock vehicles accelerate progressively for beginner-friendly control" <|
            \_ ->
                let
                    tr =
                        Track.getTrack SunsetSpeedway

                    straight =
                        Track.pointAtDist tr 40.0

                    ang =
                        atan2 straight.tangent.y straight.tangent.x

                    gas =
                        { neutralInput | throttle = 1.0 }

                    stepN n c =
                        if n <= 0 then
                            c

                        else
                            stepN (n - 1) (Physics.stepCar Game.fixedDt 3 n tr gas c).car

                    -- After 1 second (60 steps), stock Kart should have built moderate speed (< 80% maxSpeed)
                    after1s =
                        makeTestCar Kart125 stockUpgrades straight.pos ang |> stepN 60
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 100.0 after1s.speed
                    , \_ -> Expect.lessThan (after1s.spec.maxSpeed * 0.85) after1s.speed
                    ]
                    ()
        , test "sustained strong high-speed turn loses traction depending on speed, vehicle, and upgrades" <|
            \_ ->
                let
                    tr =
                        Track.getTrack SunsetSpeedway

                    straight =
                        Track.pointAtDist tr 40.0

                    ang =
                        atan2 straight.tangent.y straight.tangent.x

                    hardTurn =
                        { neutralInput | throttle = 1.0, steer = 1.0 }

                    -- Step a car starting at initial speed on asphalt through a sustained 0.65s turn
                    runTurn initSpeed vid upgrades =
                        let
                            c0 =
                                makeTestCar vid upgrades straight.pos ang

                            cStart =
                                { c0
                                    | vel = { x = cos ang * initSpeed, y = sin ang * initSpeed }
                                    , speed = initSpeed
                                }

                            go n c skidsAcc =
                                if n <= 0 then
                                    ( c, skidsAcc )

                                else
                                    let
                                        -- Keep car on asphalt straight for controlled surface-isolated test
                                        cOnAsphalt =
                                            { c | pos = straight.pos }

                                        res =
                                            Physics.stepCar Game.fixedDt 3 n tr hardTurn cOnAsphalt
                                    in
                                    go (n - 1) res.car (List.length res.skids + skidsAcc)
                        in
                        go 40 cStart 0

                    ( slowGt, _ ) =
                        runTurn 110.0 GtCoupe stockUpgrades

                    ( fastStockGt, fastSkids ) =
                        runTurn 290.0 GtCoupe stockUpgrades

                    ( fastUpgradedGt, _ ) =
                        runTurn 290.0 GtCoupe { stockUpgrades | tires = 5, aero = 5 }

                    ( fastKart, _ ) =
                        runTurn 260.0 Kart125 stockUpgrades

                    ( fastGtSameSpeed, _ ) =
                        runTurn 260.0 GtCoupe stockUpgrades

                    -- Recovery test: release steering & throttle for 0.7s -> tireLoad drops
                    recover n c =
                        if n <= 0 then
                            c

                        else
                            let
                                res =
                                    Physics.stepCar Game.fixedDt 3 n tr neutralInput { c | pos = straight.pos }
                            in
                            recover (n - 1) res.car

                    recoveredGt =
                        recover 42 fastStockGt
                in
                Expect.all
                    [ \_ -> Expect.lessThan 0.35 slowGt.tireLoad
                    , \_ -> Expect.greaterThan 0.55 fastStockGt.tireLoad
                    , \_ -> Expect.greaterThan 0 fastSkids
                    , \_ -> Expect.lessThan fastStockGt.tireLoad fastUpgradedGt.tireLoad
                    , \_ -> Expect.greaterThan fastKart.tireLoad fastGtSameSpeed.tireLoad
                    , \_ -> Expect.lessThan fastStockGt.tireLoad recoveredGt.tireLoad
                    ]
                    ()
        ]


collisionTests : () -> Test
collisionTests _ =
    describe "Barrier and car-to-car collisions"
        [ test "hitting a barrier band keeps car inside corridor, bounces velocity, and counts impact" <|
            \_ ->
                let
                    tr =
                        Track.getTrack SunsetSpeedway

                    sample =
                        Track.pointAtDist tr 80.0

                    -- Place car near the outer barrier driving straight outward at high speed
                    nearWall =
                        { x = sample.pos.x + sample.normal.x * (tr.barrierDist - 12.0)
                        , y = sample.pos.y + sample.normal.y * (tr.barrierDist - 12.0)
                        }

                    outAngle =
                        atan2 sample.normal.y sample.normal.x

                    car0 =
                        makeTestCar GtCoupe stockUpgrades nearWall outAngle

                    movingCar =
                        { car0
                            | vel = { x = sample.normal.x * 260.0, y = sample.normal.y * 260.0 }
                            , speed = 260.0
                        }

                    res =
                        Physics.stepCar Game.fixedDt 3 1 tr neutralInput movingCar

                    qAfter =
                        Track.queryTrack tr res.car.pos

                    velDotInward =
                        res.car.vel.x * qAfter.normalToCenter.x + res.car.vel.y * qAfter.normalToCenter.y
                in
                Expect.all
                    [ \_ -> Expect.lessThan tr.barrierDist qAfter.dist
                    , \_ -> Expect.greaterThan 0.0 velDotInward
                    , \_ -> Expect.greaterThan 0 res.car.collisionsCount
                    , \_ -> Expect.equal False (List.isEmpty res.particles)
                    ]
                    ()
        , test "car-to-car collision transfers more momentum change to lighter Kart than heavier GT Coupe" <|
            \_ ->
                let
                    gt0 =
                        makeTestCar GtCoupe stockUpgrades { x = 100, y = 100 } 0

                    gt =
                        { gt0 | id = 1, vel = { x = 220, y = 0 }, speed = 220 }

                    kart0 =
                        makeTestCar Kart125 stockUpgrades { x = 122, y = 100 } 0

                    kart =
                        { kart0 | id = 2, vel = { x = 0, y = 0 }, speed = 0 }

                    res =
                        Physics.resolveCarCollisions [ gt, kart ]

                    ( gtAfter, kartAfter ) =
                        case res.cars of
                            [ a, b ] ->
                                ( a, b )

                            _ ->
                                ( gt, kart )

                    gtDeltaV =
                        abs (gtAfter.vel.x - 220.0)

                    kartDeltaV =
                        abs (kartAfter.vel.x - 0.0)
                in
                Expect.all
                    [ \_ -> Expect.greaterThan 0.0 kartAfter.vel.x
                    , \_ -> Expect.lessThan 220.0 gtAfter.vel.x
                    , \_ -> Expect.greaterThan gtDeltaV kartDeltaV
                    , \_ -> Expect.greaterThan 0 kartAfter.collisionsCount
                    ]
                    ()
        ]



-- RACE FLOW & AI --------------------------------------------------------------


raceAndAiTests : () -> Test
raceAndAiTests _ =
    describe "Race orchestration and AI driving"
        [ test "countdown transitions to Racing and 7 AI opponents advance cleanly on all 6 tracks" <|
            \_ ->
                let
                    simTrack tid =
                        let
                            m0 =
                                Game.init
                                    |> Game.update (Racing.Model.SelectTrack tid)
                                    |> Game.update (Racing.Model.SetDifficulty Easy)
                                    |> Game.update Racing.Model.StartRace

                            -- 3.5s countdown + 4s racing = 450 fixed steps
                            runSteps n m =
                                if n <= 0 then
                                    m

                                else
                                    runSteps (n - 1) (Game.stepFixed Game.fixedDt neutralInput m)

                            mAfter =
                                runSteps 450 m0

                            aiCars =
                                List.filter (\c -> c.driver /= Human) mAfter.cars

                            allMoved =
                                List.all (\c -> c.totalProgress > 250.0) aiCars
                        in
                        mAfter.phase == Racing && allMoved && List.length aiCars == opponentCount && List.length mAfter.cars == 1 + opponentCount
                in
                Expect.equal True (List.all simTrack allTracks)
        , test "AI difficulty scales pace cleanly: Hard > Medium > Easy with 7 opponents each" <|
            \_ ->
                let
                    simDiff diff =
                        let
                            m0 =
                                Game.init
                                    |> Game.update (Racing.Model.SelectTrack ApexCircuit)
                                    |> Game.update (Racing.Model.SetDifficulty diff)
                                    |> Game.update Racing.Model.StartRace

                            runSteps n m =
                                if n <= 0 then
                                    m

                                else
                                    runSteps (n - 1) (Game.stepFixed Game.fixedDt neutralInput m)

                            -- 3.5s countdown + 5.5s racing = 540 fixed steps (past Turn 1 & Turn 2)
                            mAfter =
                                runSteps 540 m0

                            aiCars =
                                List.filter (\c -> c.driver /= Human) mAfter.cars

                            totalProg =
                                List.foldl (\c acc -> acc + c.totalProgress) 0.0 aiCars

                            avgProg =
                                totalProg / toFloat (max 1 (List.length aiCars))

                            bestProg =
                                List.foldl (\c acc -> max acc c.totalProgress) 0.0 aiCars
                        in
                        { count = List.length aiCars
                        , avg = avgProg
                        , best = bestProg
                        }

                    easy =
                        simDiff Easy

                    medium =
                        simDiff Medium

                    hard =
                        simDiff Hard
                in
                Expect.all
                    [ \_ -> Expect.equal 7 easy.count
                    , \_ -> Expect.equal 7 medium.count
                    , \_ -> Expect.equal 7 hard.count
                    , \_ -> Expect.greaterThan easy.avg medium.avg
                    , \_ -> Expect.greaterThan medium.avg hard.avg
                    , \_ -> Expect.greaterThan easy.best medium.best
                    , \_ -> Expect.greaterThan medium.best hard.best
                    ]
                    ()
        , test "formatTime formats lap times as M:SS.cc" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal "0:00.00" (Game.formatTime 0.0)
                    , \_ -> Expect.equal "1:05.42" (Game.formatTime 65.425)
                    ]
                    ()
        ]



-- HELPERS ---------------------------------------------------------------------


makeTestCar : VehicleId -> Racing.Model.Upgrades -> Racing.Model.Vec2 -> Float -> Car
makeTestCar vid upgrades pos angle =
    { id = 0
    , name = "Test"
    , color = "#ef4444"
    , accentColor = "#ffffff"
    , vehicleId = vid
    , upgrades = upgrades
    , spec = Vehicle.applyUpgrades vid upgrades
    , driver = Human
    , pos = pos
    , vel = { x = 0, y = 0 }
    , angle = angle
    , angVel = 0
    , steerAngle = 0
    , surface = Asphalt
    , slipRatio = 0
    , tireLoad = 0
    , speed = 0
    , braking = False
    , throttling = False
    , lap = 1
    , checkpoint = 0
    , trackDist = 0
    , totalProgress = 0
    , currentLapTime = 0
    , bestLapTime = Nothing
    , finishTime = Nothing
    , finished = False
    , collisionsCount = 0
    , impactFlash = 0
    }
