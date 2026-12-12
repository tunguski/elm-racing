module Racing.Physics exposing
    ( PhysicsOutput
    , normalizeAngle
    , resolveCarCollisions
    , stepCar
    , stepWorld
    , stepWorldWithQuery
    )

{-| 2D top-down vehicle physics engine:
  - Forward/lateral velocity decomposition with slip-angle drift
  - Distinct surface characteristics (Asphalt, Curb, Grass, Sand, Barrier)
  - Speed-sensitive downforce & steering
  - Dual-circle hull barrier (band) collisions with bounce, wall scrape & spin
  - Dual-circle car-to-car momentum transfer & rotational impulse collisions
  - Checkpoint-validated lap counting and skidmark/particle generation
-}

import Racing.Model
    exposing
        ( Car
        , ControlInput
        , Particle
        , SkidMark
        , Surface(..)
        , Track
        , Vec2
        )
import Racing.Track as Track


type alias PhysicsOutput =
    { cars : List Car
    , newSkids : List SkidMark
    , newParticles : List Particle
    }


{-| Wrap angle into (-pi, pi].
-}
normalizeAngle : Float -> Float
normalizeAngle raw =
    let
        twoPi =
            2.0 * pi

        shifted =
            raw + pi

        k =
            toFloat (floor (shifted / twoPi))
    in
    shifted - k * twoPi - pi


{-| Step all cars forward by `dt` seconds given a control function `(car -> ControlInput)`,
then resolve barrier and car-to-car collisions.
-}
stepWorld : Float -> Int -> Int -> Track -> (Car -> ControlInput) -> List Car -> PhysicsOutput
stepWorld dt totalLaps stepCount track controlFor cars =
    stepWorldWithQuery dt totalLaps stepCount track (\_ car -> controlFor car) cars


{-| Optimized world step that computes each car's track query once, shares it
with the controller/AI, skips redundant barrier sphere queries when safely
inside the track corridor, and reuses the final query for lap progress.
-}
stepWorldWithQuery :
    Float
    -> Int
    -> Int
    -> Track
    -> (Track.SurfaceQuery -> Car -> ControlInput)
    -> List Car
    -> PhysicsOutput
stepWorldWithQuery dt totalLaps stepCount track controlFor cars =
    let
        stepped =
            List.map
                (\car ->
                    let
                        q0 =
                            Track.queryTrack track car.pos
                    in
                    stepCarKinematics dt stepCount track q0 (controlFor q0 car) car
                )
                cars

        carsAfterDrive =
            List.map .car stepped

        skidsFromDrive =
            List.concatMap .skids stepped

        particlesFromDrive =
            List.concatMap .particles stepped

        -- Resolve car-to-car impacts
        pass1 =
            resolveCarCollisions carsAfterDrive

        -- Enforce barrier boundaries & update lap progress in a single pass
        afterBarriers =
            List.map
                (\c ->
                    let
                        bRes =
                            resolveBarrierCollision track c

                        qFinal =
                            Track.queryTrack track bRes.car.pos
                    in
                    { car = updateLapProgress dt totalLaps track qFinal bRes.car
                    , particles = bRes.particles
                    }
                )
                pass1.cars

        finalCars =
            List.map .car afterBarriers

        barrierParticles =
            List.concatMap .particles afterBarriers
    in
    { cars = finalCars
    , newSkids = skidsFromDrive
    , newParticles = particlesFromDrive ++ pass1.particles ++ barrierParticles
    }


{-| Standalone single-car step (used by unit tests): kinematics + barrier + lap update.
-}
stepCar :
    Float
    -> Int
    -> Int
    -> Track
    -> ControlInput
    -> Car
    -> { car : Car, skids : List SkidMark, particles : List Particle }
stepCar dt totalLaps stepCount track input car =
    let
        q0 =
            Track.queryTrack track car.pos

        kin =
            stepCarKinematics dt stepCount track q0 input car

        bRes =
            resolveBarrierCollision track kin.car

        qFinal =
            Track.queryTrack track bRes.car.pos
    in
    { car = updateLapProgress dt totalLaps track qFinal bRes.car
    , skids = kin.skids
    , particles = kin.particles ++ bRes.particles
    }


stepCarKinematics :
    Float
    -> Int
    -> Track
    -> Track.SurfaceQuery
    -> ControlInput
    -> Car
    -> { car : Car, skids : List SkidMark, particles : List Particle }
stepCarKinematics dt stepCount track query0 input car =
    let
        spec =
            car.spec

        prevPos =
            car.pos

        surf =
            query0.surface

        sProps =
            Track.surfaceProps surf

        isOffTrack =
            surf == Grass || surf == Sand

        offTrackScale =
            if isOffTrack then
                spec.offTrackPenalty

            else
                1.0

        -- Basis vectors from current heading
        fwdX =
            cos car.angle

        fwdY =
            sin car.angle

        rightX =
            -fwdY

        rightY =
            fwdX

        -- Decompose current velocity into forward and lateral components
        vFwd0 =
            car.vel.x * fwdX + car.vel.y * fwdY

        vLat0 =
            car.vel.x * rightX + car.vel.y * rightY

        speed0 =
            sqrt (car.vel.x * car.vel.x + car.vel.y * car.vel.y)

        -- Smooth steering ramp: quick taps give gentle micro-corrections while
        -- holding a direction ramps cleanly to full lock for tight hairpins.
        steerCmd =
            clamp -1 1 input.steer

        currentNormSteer =
            clamp -1.0 1.0 (car.steerAngle / 0.52)

        steerLerpRate =
            if abs steerCmd < 0.05 then
                14.0

            else if steerCmd * currentNormSteer < 0 then
                16.0

            else
                9.5

        smoothSteer =
            currentNormSteer + (steerCmd - currentNormSteer) * min 1.0 (dt * steerLerpRate)

        visualSteer =
            smoothSteer * 0.52

        steerAuthority =
            clamp 0 1 (abs vFwd0 / 48.0)

        highSpeedDamp =
            1.0 / (1.0 + spec.speedSteerFactor * (speed0 / 240.0))

        reverseSign =
            if vFwd0 < -6.0 then
                -1.0

            else
                1.0

        handbrakeSteerBoost =
            if input.handbrake && speed0 > 45.0 then
                1.28

            else
                1.0

        surfaceSteerFactor =
            case surf of
                Asphalt ->
                    1.0

                Curb ->
                    0.93

                Grass ->
                    0.76

                Sand ->
                    0.62

                Barrier ->
                    0.7

        targetSteerYaw =
            smoothSteer
                * spec.steerRate
                * steerAuthority
                * highSpeedDamp
                * handbrakeSteerBoost
                * surfaceSteerFactor
                * reverseSign

        -- Longitudinal controls needed for friction-circle traction budget
        throttle =
            clamp 0 1 input.throttle

        brake =
            clamp 0 1 input.brake

        isBraking =
            (brake > 0.05 && vFwd0 > 8.0) || (input.handbrake && speed0 > 20.0)

        -- Friction circle & sustained-turn tire load buildup:
        -- At speed, holding a longer, stronger turn saturates tire grip and causes
        -- progressive traction loss (dependent on vehicle, surface, and upgrades).
        baseLatGrip =
            if input.handbrake then
                spec.handbrakeGrip

            else
                spec.lateralGrip

        downforceMult =
            1.0 + spec.downforceGrip * ((speed0 / 350.0) * (speed0 / 350.0))

        brakeLockTax =
            if isBraking then
                brake * max 0.06 (0.20 - 0.024 * toFloat car.upgrades.brakes)

            else
                0.0

        frictionCircleScale =
            clamp 0.48 1.0 (1.0 - throttle * spec.throttleOversteer - brakeLockTax)

        peakLatGrip =
            baseLatGrip * sProps.grip * downforceMult * frictionCircleScale / (0.65 + 0.35 * offTrackScale)

        latDemand =
            abs (vFwd0 * targetSteerYaw) + abs vLat0 * 1.85

        demandRatio =
            latDemand / max 60.0 peakLatGrip

        rawTireLoad =
            if input.handbrake && speed0 > 55.0 then
                car.tireLoad + 4.5 * dt

            else if demandRatio > 0.74 then
                car.tireLoad + (demandRatio - 0.74) * spec.tractionBuildRate * dt

            else
                car.tireLoad - max 0.25 (0.82 - demandRatio) * spec.tractionRecovery * dt

        newTireLoad =
            clamp 0.0 1.0 rawTireLoad

        -- Pacejka-style grip drop-off once sustained tire load crosses breakaway (0.52)
        breakaway =
            clamp 0.0 1.0 ((newTireLoad - 0.52) / 0.48)

        kineticScale =
            1.0 - breakaway * (1.0 - spec.slideGripRatio)

        -- Oversteer tail kick when staying on throttle after traction breaks
        oversteerYaw =
            if breakaway > 0.05 && speed0 > 75.0 && abs smoothSteer > 0.15 then
                smoothSteer
                    * breakaway
                    * (0.35 + throttle * spec.throttleOversteer * 2.2)
                    * reverseSign

            else
                0.0

        -- Curb rumble jitter (reduced by Aero & Susp upgrades via curbStability)
        curbJitter =
            if sProps.curbJitter > 0 && speed0 > 40.0 then
                sin (toFloat stepCount * 0.9 + toFloat car.id * 1.7)
                    * sProps.curbJitter
                    * (1.0 - spec.curbStability)
                    * clamp 0 1 (speed0 / 260.0)

            else
                0.0

        -- Decay any collision angular velocity smoothly
        angDamp =
            e ^ (-5.2 * (0.7 + 0.5 * spec.curbStability) * dt)

        angVel1 =
            car.angVel * angDamp + curbJitter * dt

        -- Mild front-end push when heavily sliding, offset by throttle oversteer
        slideSteerAuthority =
            1.0 - breakaway * 0.18

        newAngle =
            normalizeAngle (car.angle + (targetSteerYaw * slideSteerAuthority + oversteerYaw + angVel1) * dt)

        -- Re-project velocity onto new heading so turning redirects momentum via tire grip
        nFwdX =
            cos newAngle

        nFwdY =
            sin newAngle

        nRightX =
            -nFwdY

        nRightY =
            nFwdX

        vFwdPre =
            car.vel.x * nFwdX + car.vel.y * nFwdY

        vLatPre =
            car.vel.x * nRightX + car.vel.y * nRightY

        -- Longitudinal forces: throttle, braking, reverse, rolling resistance & aero drag
        massAccelScale =
            1.0 / (0.65 + 0.35 * spec.mass)

        drivePenalty =
            if isOffTrack then
                1.0 / offTrackScale

            else
                1.0

        -- Wheelspin reduces forward drive efficiency once traction breaks
        slideDriveScale =
            1.0 - breakaway * 0.26

        -- Smooth top-speed torque curve
        speedRatio =
            clamp 0 1.25 (max 0 vFwdPre / max 1 spec.maxSpeed)

        powerCurve =
            clamp 0.08 1.0 (1.08 - 0.88 * speedRatio * speedRatio)

        engineAccel =
            if throttle > 0 then
                throttle * spec.engineForce * massAccelScale * sProps.traction * drivePenalty * slideDriveScale * powerCurve

            else
                0.0

        brakeOrReverseAccel =
            if brake > 0 then
                if vFwdPre > 8.0 then
                    -brake * spec.brakeForce * (0.45 + 0.55 * sProps.grip) * (1.0 - breakaway * 0.2)

                else if vFwdPre > -spec.reverseSpeed then
                    -brake * spec.engineForce * 0.42 * sProps.traction

                else
                    0.0

            else
                0.0

        handbrakeDecel =
            if input.handbrake && abs vFwdPre > 10.0 then
                -signOf vFwdPre * spec.brakeForce * 0.42 * (0.5 + 0.5 * sProps.grip)

            else
                0.0

        rollingDragCoeff =
            sProps.rollingDrag * offTrackScale

        dragAccel =
            -(rollingDragCoeff * vFwdPre) - (spec.aeroDrag * vFwdPre * abs vFwdPre)

        vFwdRaw =
            vFwdPre + (engineAccel + brakeOrReverseAccel + handbrakeDecel + dragAccel) * dt

        -- Stop tiny creeping when braking to a halt
        vFwd1 =
            if brake > 0 && vFwdPre > 0 && vFwdRaw < 0 then
                0.0

            else if throttle == 0 && brake == 0 && abs vFwdRaw < 2.0 then
                0.0

            else
                clamp -spec.reverseSpeed (spec.maxSpeed * 1.12) vFwdRaw

        -- Effective lateral tire grip drops from static peak to kinetic friction on breakaway
        effLatGrip =
            peakLatGrip * kineticScale

        maxLatDelta =
            effLatGrip * dt

        absVLat =
            abs vLatPre

        ( vLat1, rawSlip ) =
            if absVLat <= maxLatDelta then
                ( 0.0
                , clamp 0 1 (absVLat / max 1.0 (maxLatDelta * 1.35))
                )

            else
                let
                    reduced =
                        vLatPre - signOf vLatPre * maxLatDelta

                    -- Natural slide damping (slightly lower while actively sliding so drift carries)
                    slideDamp =
                        if breakaway > 0.2 then
                            0.65

                        else
                            1.45

                    damped =
                        reduced * (e ^ (-slideDamp * dt))
                in
                ( damped
                , clamp 0 1 (absVLat / (maxLatDelta + 42.0))
                )

        slipRatio =
            max rawSlip (breakaway * 0.85)

        -- Sliding sideways scrubs forward speed (smooth clean lines stay fastest)
        vFwdFinal =
            vFwd1 * (1.0 - (slipRatio * 0.16 + breakaway * 0.14) * dt)

        -- Reconstruct world velocity
        vx1 =
            nFwdX * vFwdFinal + nRightX * vLat1

        vy1 =
            nFwdY * vFwdFinal + nRightY * vLat1

        newPos =
            { x = car.pos.x + vx1 * dt
            , y = car.pos.y + vy1 * dt
            }

        speed1 =
            sqrt (vx1 * vx1 + vy1 * vy1)

        carNext =
            { car
                | pos = newPos
                , vel = { x = vx1, y = vy1 }
                , angle = newAngle
                , angVel = angVel1
                , steerAngle = visualSteer
                , surface = surf
                , slipRatio = slipRatio
                , tireLoad = newTireLoad
                , speed = speed1
                , braking = isBraking
                , throttling = throttle > 0.2 && not isBraking
                , impactFlash = max 0 (car.impactFlash - dt)
            }

        -- Generate tire skidmarks when traction breaks, drifting, or off-track in sand
        newSkids =
            if (newTireLoad > 0.54 || slipRatio > 0.36 || (input.handbrake && speed1 > 70.0) || (surf == Sand && speed1 > 55.0)) && speed1 > 38.0 then
                let
                    rearX =
                        carNext.pos.x - nFwdX * (spec.length * 0.34)

                    rearY =
                        carNext.pos.y - nFwdY * (spec.length * 0.34)

                    prevRearX =
                        prevPos.x - fwdX * (spec.length * 0.34)

                    prevRearY =
                        prevPos.y - fwdY * (spec.length * 0.34)

                    wheelHalf =
                        spec.width * 0.36
                in
                [ { x1 = prevRearX + rightX * wheelHalf
                  , y1 = prevRearY + rightY * wheelHalf
                  , x2 = rearX + nRightX * wheelHalf
                  , y2 = rearY + nRightY * wheelHalf
                  , color = sProps.skidColor
                  , age = 0
                  }
                , { x1 = prevRearX - rightX * wheelHalf
                  , y1 = prevRearY - rightY * wheelHalf
                  , x2 = rearX - nRightX * wheelHalf
                  , y2 = rearY - nRightY * wheelHalf
                  , color = sProps.skidColor
                  , age = 0
                  }
                ]

            else
                []

        -- Dust particles on sand/grass or tire smoke when sliding past traction limit
        dustParticles =
            if modBy 3 (stepCount + car.id) == 0 then
                if (surf == Sand || surf == Grass) && speed1 > 50.0 then
                    let
                        dustColor =
                            if surf == Sand then
                                "#e5c588"

                            else
                                "#7cb342"

                        rearX =
                            carNext.pos.x - nFwdX * (spec.length * 0.42)

                        rearY =
                            carNext.pos.y - nFwdY * (spec.length * 0.42)
                    in
                    [ { x = rearX
                      , y = rearY
                      , vx = -vx1 * 0.15 + nRightX * (sin (toFloat stepCount) * 18.0)
                      , vy = -vy1 * 0.15 + nRightY * (cos (toFloat stepCount) * 18.0)
                      , color = dustColor
                      , radius = 3.8
                      , life = 0.36
                      , maxLife = 0.36
                      }
                    ]

                else if (newTireLoad > 0.66 || slipRatio > 0.55) && speed1 > 95.0 then
                    let
                        rearX =
                            carNext.pos.x - nFwdX * (spec.length * 0.42)

                        rearY =
                            carNext.pos.y - nFwdY * (spec.length * 0.42)
                    in
                    [ { x = rearX
                      , y = rearY
                      , vx = -vx1 * 0.08
                      , vy = -vy1 * 0.08
                      , color = "#cbd5e1"
                      , radius = 3.2
                      , life = 0.28
                      , maxLife = 0.28
                      }
                    ]

                else
                    []

            else
                []
    in
    { car = carNext
    , skids = newSkids
    , particles = dustParticles
    }


{-| Check both front and rear hull circles against the track's solid barrier band,
with a fast center-distance early-out when the car is safely away from the wall.
-}
resolveBarrierCollision : Track -> Car -> { car : Car, particles : List Particle }
resolveBarrierCollision track car =
    let
        spec =
            car.spec

        qCenter =
            Track.queryTrack track car.pos

        safeDist =
            track.barrierDist - spec.hullOffset - spec.hullRadius - 1.0
    in
    if qCenter.dist < safeDist then
        { car = car, particles = [] }

    else
        let
            fwdX =
                cos car.angle

            fwdY =
                sin car.angle

            frontOffset =
                { x = fwdX * spec.hullOffset, y = fwdY * spec.hullOffset }

            rearOffset =
                { x = -fwdX * spec.hullOffset, y = -fwdY * spec.hullOffset }

            checkSphere offset ( c, parts ) =
                let
                    spherePos =
                        { x = c.pos.x + offset.x
                        , y = c.pos.y + offset.y
                        }

                    q =
                        Track.queryTrack track spherePos

                    maxAllowed =
                        track.barrierDist - spec.hullRadius
                in
                if q.dist > maxAllowed then
                    let
                        penetration =
                            q.dist - maxAllowed

                        nx =
                            q.normalToCenter.x

                        ny =
                            q.normalToCenter.y

                        -- Push car center inward along barrier normal
                        pushedPos =
                            { x = c.pos.x + nx * penetration
                            , y = c.pos.y + ny * penetration
                            }

                        -- Velocity of the contact point including angular velocity
                        vpX =
                            c.vel.x - c.angVel * offset.y

                        vpY =
                            c.vel.y + c.angVel * offset.x

                        vn =
                            vpX * nx + vpY * ny
                    in
                    if vn < 0 then
                        let
                            e =
                                spec.restitution

                            -- Tangent along the barrier wall
                            tx =
                                -ny

                            ty =
                                nx

                            vt =
                                c.vel.x * tx + c.vel.y * ty

                            -- Wall scrape slows tangential velocity proportional to impact
                            scrape =
                                clamp 0.04 0.32 (abs vn * 0.0014 + 0.05)

                            newVn =
                                -(e * vn)

                            newVt =
                                vt * (1.0 - scrape)

                            newVx =
                                nx * newVn + tx * newVt

                            newVy =
                                ny * newVn + ty * newVt

                            -- Impulse torque deflects nose naturally along the wall
                            impX =
                                (newVx - c.vel.x) * spec.mass

                            impY =
                                (newVy - c.vel.y) * spec.mass

                            torque =
                                (offset.x * impY - offset.y * impX) / max 0.25 spec.inertia

                            newAngVel =
                                clamp -4.2 4.2 (c.angVel + torque * 0.0055)

                            hitHard =
                                abs vn > 38.0

                            sparks =
                                if hitHard then
                                    makeSparks spherePos nx ny 3

                                else
                                    []
                        in
                        ( { c
                            | pos = pushedPos
                            , vel = { x = newVx, y = newVy }
                            , speed = sqrt (newVx * newVx + newVy * newVy)
                            , angVel = newAngVel
                            , collisionsCount =
                                if hitHard && c.impactFlash <= 0.02 then
                                    c.collisionsCount + 1

                                else
                                    c.collisionsCount
                            , impactFlash =
                                if hitHard then
                                    0.22

                                else
                                    c.impactFlash
                          }
                        , sparks ++ parts
                        )

                    else
                        ( { c | pos = pushedPos }, parts )

                else
                    ( c, parts )

            ( car1, parts1 ) =
                checkSphere frontOffset ( car, [] )

            ( car2, parts2 ) =
                checkSphere rearOffset ( car1, parts1 )
        in
        { car = car2, particles = parts2 }


{-| Pairwise car-to-car collision resolution using dual-circle hulls (front + rear)
for realistic side-to-side rubbing, rear-end bumps, and mass-weighted momentum transfer.
-}
resolveCarCollisions : List Car -> { cars : List Car, particles : List Particle }
resolveCarCollisions cars =
    let
        go remaining resolved partsAcc =
            case remaining of
                [] ->
                    { cars = List.reverse resolved, particles = partsAcc }

                car :: rest ->
                    let
                        ( updatedCar, updatedRest, newParts ) =
                            collideOneAgainstMany car rest [] []
                    in
                    go updatedRest (updatedCar :: resolved) (newParts ++ partsAcc)

        collideOneAgainstMany c others accOthers accParts =
            case others of
                [] ->
                    ( c, List.reverse accOthers, accParts )

                other :: tail ->
                    let
                        res =
                            collidePair c other
                    in
                    collideOneAgainstMany res.carA tail (res.carB :: accOthers) (res.particles ++ accParts)
    in
    go cars [] []


collidePair : Car -> Car -> { carA : Car, carB : Car, particles : List Particle }
collidePair carA carB =
    let
        -- Quick broad-phase rejection
        dx0 =
            carB.pos.x - carA.pos.x

        dy0 =
            carB.pos.y - carA.pos.y

        maxReach =
            carA.spec.hullOffset + carA.spec.hullRadius + carB.spec.hullOffset + carB.spec.hullRadius + 2.0
    in
    if dx0 * dx0 + dy0 * dy0 > maxReach * maxReach then
        { carA = carA, carB = carB, particles = [] }

    else
        let
            spheresOf c =
                let
                    fx =
                        cos c.angle * c.spec.hullOffset

                    fy =
                        sin c.angle * c.spec.hullOffset
                in
                [ { ox = fx, oy = fy, r = c.spec.hullRadius }
                , { ox = -fx, oy = -fy, r = c.spec.hullRadius }
                ]

            spheresA =
                spheresOf carA

            spheresB =
                spheresOf carB

            -- Find deepest overlapping sphere pair between carA and carB
            bestHit =
                List.foldl
                    (\sA bestA ->
                        List.foldl
                            (\sB best ->
                                let
                                    ax =
                                        carA.pos.x + sA.ox

                                    ay =
                                        carA.pos.y + sA.oy

                                    bx =
                                        carB.pos.x + sB.ox

                                    by =
                                        carB.pos.y + sB.oy

                                    dx =
                                        bx - ax

                                    dy =
                                        by - ay

                                    distSq =
                                        dx * dx + dy * dy

                                    minDist =
                                        sA.r + sB.r
                                in
                                if distSq < minDist * minDist then
                                    let
                                        dist =
                                            sqrt distSq

                                        pen =
                                            minDist - dist
                                    in
                                    case best of
                                        Nothing ->
                                            Just { sA = sA, sB = sB, dx = dx, dy = dy, dist = dist, pen = pen }

                                        Just prev ->
                                            if pen > prev.pen then
                                                Just { sA = sA, sB = sB, dx = dx, dy = dy, dist = dist, pen = pen }

                                            else
                                                best

                                else
                                    best
                            )
                            bestA
                            spheresB
                    )
                    Nothing
                    spheresA
        in
        case bestHit of
            Nothing ->
                { carA = carA, carB = carB, particles = [] }

            Just hit ->
                let
                    ( nx, ny ) =
                        if hit.dist > 0.001 then
                            ( hit.dx / hit.dist, hit.dy / hit.dist )

                        else
                            ( 1.0, 0.0 )

                    invMassA =
                        1.0 / max 0.2 carA.spec.mass

                    invMassB =
                        1.0 / max 0.2 carB.spec.mass

                    invMassSum =
                        invMassA + invMassB

                    -- Separate cars inversely proportional to mass
                    corr =
                        hit.pen * 1.02 / invMassSum

                    posA =
                        { x = carA.pos.x - nx * corr * invMassA
                        , y = carA.pos.y - ny * corr * invMassA
                        }

                    posB =
                        { x = carB.pos.x + nx * corr * invMassB
                        , y = carB.pos.y + ny * corr * invMassB
                        }

                    -- Relative velocity of B wrt A at contact
                    rvx =
                        carB.vel.x - carA.vel.x

                    rvy =
                        carB.vel.y - carA.vel.y

                    velAlongNormal =
                        rvx * nx + rvy * ny
                in
                if velAlongNormal > 0 then
                    -- Separating already: just keep positional separation
                    { carA = { carA | pos = posA }
                    , carB = { carB | pos = posB }
                    , particles = []
                    }

                else
                    let
                        e =
                            min 0.48 ((carA.spec.restitution + carB.spec.restitution) * 0.55)

                        j =
                            -((1.0 + e) * velAlongNormal) / invMassSum

                        impX =
                            j * nx

                        impY =
                            j * ny

                        -- Mild tangential rubbing friction
                        tx =
                            -ny

                        ty =
                            nx

                        vt =
                            rvx * tx + rvy * ty

                        jt =
                            clamp -(j * 0.22) (j * 0.22) (-(vt / invMassSum))

                        totalImpX =
                            impX + jt * tx

                        totalImpY =
                            impY + jt * ty

                        velA =
                            { x = carA.vel.x - totalImpX * invMassA
                            , y = carA.vel.y - totalImpY * invMassA
                            }

                        velB =
                            { x = carB.vel.x + totalImpX * invMassB
                            , y = carB.vel.y + totalImpY * invMassB
                            }

                        -- Rotational reaction (PIT-style tail kick / bump deflection)
                        torqueA =
                            (-(hit.sA.ox * totalImpY - hit.sA.oy * totalImpX)) / max 0.25 carA.spec.inertia

                        torqueB =
                            (hit.sB.ox * totalImpY - hit.sB.oy * totalImpX) / max 0.25 carB.spec.inertia

                        angVelA =
                            clamp -4.5 4.5 (carA.angVel + torqueA * 0.0045)

                        angVelB =
                            clamp -4.5 4.5 (carB.angVel + torqueB * 0.0045)

                        hitHard =
                            abs velAlongNormal > 30.0

                        contactPos =
                            { x = (posA.x + hit.sA.ox + posB.x + hit.sB.ox) * 0.5
                            , y = (posA.y + hit.sA.oy + posB.y + hit.sB.oy) * 0.5
                            }

                        sparks =
                            if hitHard then
                                makeSparks contactPos tx ty 4

                            else
                                []
                    in
                    { carA =
                        { carA
                            | pos = posA
                            , vel = velA
                            , speed = sqrt (velA.x * velA.x + velA.y * velA.y)
                            , angVel = angVelA
                            , collisionsCount =
                                if hitHard && carA.impactFlash <= 0.02 then
                                    carA.collisionsCount + 1

                                else
                                    carA.collisionsCount
                            , impactFlash =
                                if hitHard then
                                    0.22

                                else
                                    carA.impactFlash
                        }
                    , carB =
                        { carB
                            | pos = posB
                            , vel = velB
                            , speed = sqrt (velB.x * velB.x + velB.y * velB.y)
                            , angVel = angVelB
                            , collisionsCount =
                                if hitHard && carB.impactFlash <= 0.02 then
                                    carB.collisionsCount + 1

                                else
                                    carB.collisionsCount
                            , impactFlash =
                                if hitHard then
                                    0.22

                                else
                                    carB.impactFlash
                        }
                    , particles = sparks
                    }


makeSparks : Vec2 -> Float -> Float -> Int -> List Particle
makeSparks pos nx ny count =
    List.range 1 count
        |> List.map
            (\i ->
                let
                    fi =
                        toFloat i

                    spread =
                        (fi - (toFloat count + 1) * 0.5) * 0.65

                    baseAng =
                        atan2 ny nx + spread

                    spd =
                        75.0 + fi * 28.0
                in
                { x = pos.x
                , y = pos.y
                , vx = cos baseAng * spd
                , vy = sin baseAng * spd
                , color =
                    if modBy 2 i == 0 then
                        "#fde047"

                    else
                        "#fb923c"
                , radius = 2.4
                , life = 0.22
                , maxLife = 0.22
                }
            )


{-| Track sequential 4-sector checkpoints and increment laps cleanly without
allowing reverse-line or shortcut exploits.
-}
updateLapProgress : Float -> Int -> Track -> Track.SurfaceQuery -> Car -> Car
updateLapProgress dt totalLaps track query car =
    let
        totalLen =
            max 1.0 track.totalLength

        prevDist =
            car.trackDist

        newDist =
            query.trackDist

        sector =
            clamp 0 3 (floor ((newDist / totalLen) * 4.0))

        -- Cars spawn on the starting grid behind the finish line (sector 3) with checkpoint = -1.
        -- Once they cross into sector 0, checkpoint becomes 0; then 1, 2, 3 in sequence.
        nextCheckpoint =
            if car.checkpoint < 0 then
                if sector == 0 then
                    0

                else
                    -1

            else if sector == car.checkpoint + 1 then
                sector

            else
                car.checkpoint

        crossedFinish =
            car.checkpoint >= 3 && prevDist > totalLen * 0.72 && newDist < totalLen * 0.28

        nextLapTime =
            car.currentLapTime + dt
    in
    if car.finished then
        { car
            | trackDist = newDist
            , totalProgress = toFloat totalLaps * totalLen + 1000.0
        }

    else if crossedFinish then
        let
            nextBest =
                case car.bestLapTime of
                    Nothing ->
                        Just nextLapTime

                    Just prevBest ->
                        Just (min prevBest nextLapTime)

            nextLap =
                car.lap + 1

            isDone =
                nextLap > totalLaps

            progress =
                toFloat (nextLap - 1) * totalLen + newDist
        in
        { car
            | lap =
                if isDone then
                    totalLaps

                else
                    nextLap
            , checkpoint = 0
            , trackDist = newDist
            , totalProgress = progress
            , currentLapTime = 0.0
            , bestLapTime = nextBest
            , finished = isDone
        }

    else
        let
            -- Handle pre-start-line cars cleanly so grid order is preserved before crossing start line
            unwrappedDist =
                if car.checkpoint < 0 && newDist > totalLen * 0.5 then
                    newDist - totalLen

                else
                    newDist

            progress =
                toFloat (car.lap - 1) * totalLen + unwrappedDist
        in
        { car
            | checkpoint = nextCheckpoint
            , trackDist = newDist
            , totalProgress = progress
            , currentLapTime = nextLapTime
        }


signOf : Float -> Float
signOf x =
    if x > 0 then
        1.0

    else if x < 0 then
        -1.0

    else
        0.0
