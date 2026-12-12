module Racing.Ai exposing (computeInput, computeInputWithQuery)

{-| Pure racing AI controller with three distinct difficulty tiers:
  - Easy: approachable baseline (fixed line offset, conservative corner braking).
  - Medium: apex-seeking line, later braking, cleaner overtaking.
  - Hard: aggressive apex clipping, threshold corner speed, smooth traction
    modulation, and early overtaking decisions.

All AI drivers emit the exact same `ControlInput` record as a human player and
run through the exact same physics engine, surfaces, and collisions.

-}

import Racing.Model
    exposing
        ( AiProfile
        , Car
        , ControlInput
        , Difficulty(..)
        , Surface(..)
        , Track
        , neutralInput
        )
import Racing.Physics as Physics
import Racing.Track as Track


computeInput : Track -> List Car -> AiProfile -> Car -> ControlInput
computeInput track allCars profile car =
    computeInputWithQuery track (Track.queryTrack track car.pos) allCars profile car


computeInputWithQuery : Track -> Track.SurfaceQuery -> List Car -> AiProfile -> Car -> ControlInput
computeInputWithQuery track query allCars profile car =
    if car.finished then
        -- Coast smoothly around the track on cooldown lap
        followLine track query allCars { profile | skill = 0.45, difficulty = Easy } car

    else
        followLine track query allCars profile car


followLine : Track -> Track.SurfaceQuery -> List Car -> AiProfile -> Car -> ControlInput
followLine track query allCars profile car =
    let
        -- Dynamic lookahead distance scales with speed
        lookahead =
            case profile.difficulty of
                Easy ->
                    clamp 46.0 145.0 (car.speed * 0.34 + 30.0)

                Medium ->
                    clamp 48.0 155.0 (car.speed * 0.36 + 32.0)

                Hard ->
                    clamp 50.0 165.0 (car.speed * 0.38 + 34.0)

        -- Sample upcoming track points for apex detection & corner braking
        nearSample =
            Track.pointAtDist track (query.trackDist + 35.0)

        targetSample =
            Track.pointAtDist track (query.trackDist + lookahead)

        farSample =
            Track.pointAtDist track (query.trackDist + lookahead * 1.15)

        -- Medium & Hard AI hug the inside apex of upcoming corners
        apexOffset =
            computeApexOffset track profile.difficulty query.tangent farSample.tangent targetSample.segment.curvature

        -- Avoid nearby cars immediately ahead by shifting lateral line cleanly
        avoidRange =
            case profile.difficulty of
                Easy ->
                    85.0

                Medium ->
                    100.0

                Hard ->
                    115.0

        avoidOffset =
            computeAvoidanceOffset track avoidRange car allCars

        baseLine =
            case profile.difficulty of
                Easy ->
                    profile.lineOffset

                Medium ->
                    profile.lineOffset * 0.55 + apexOffset

                Hard ->
                    profile.lineOffset * 0.25 + apexOffset

        maxLateral =
            case profile.difficulty of
                Easy ->
                    track.roadHalfWidth * 0.65

                Medium ->
                    track.roadHalfWidth * 0.72

                Hard ->
                    track.roadHalfWidth * 0.78

        targetOffset =
            clamp -maxLateral maxLateral (baseLine + avoidOffset)

        targetPos =
            { x = targetSample.pos.x + targetSample.normal.x * targetOffset
            , y = targetSample.pos.y + targetSample.normal.y * targetOffset
            }

        dx =
            targetPos.x - car.pos.x

        dy =
            targetPos.y - car.pos.y

        desiredAngle =
            atan2 dy dx

        angleErr =
            Physics.normalizeAngle (desiredAngle - car.angle)

        cornerFactor =
            min query.segment.targetSpeedFactor
                (min nearSample.segment.targetSpeedFactor farSample.segment.targetSpeedFactor)

        -- Vehicles with higher grip/downforce can carry more corner speed
        gripBonus =
            clamp 0.84 1.22 ((car.spec.lateralGrip + car.spec.downforceGrip * 175.0) / 430.0)

        diffPaceBoost =
            case profile.difficulty of
                Easy ->
                    1.0

                Medium ->
                    1.07

                Hard ->
                    1.15

        offTrackCaution =
            case car.surface of
                Sand ->
                    0.75

                Grass ->
                    0.82

                _ ->
                    1.0

        -- Smooth traction management when tires approach breakaway
        tractionMod =
            case profile.difficulty of
                Easy ->
                    if car.tireLoad > 0.65 then
                        0.84

                    else
                        1.0

                Medium ->
                    if car.tireLoad > 0.70 then
                        0.90

                    else
                        1.0

                Hard ->
                    if car.tireLoad > 0.78 then
                        0.94

                    else
                        1.0

        targetSpeed =
            car.spec.maxSpeed
                * clamp 0.34 1.0 (cornerFactor * gripBonus * diffPaceBoost * profile.skill * offTrackCaution * tractionMod)

        -- Recovery if pinned against a barrier facing badly away from the track
        facingAway =
            abs angleErr > 2.05 && car.speed < 35.0 && query.dist > track.roadHalfWidth * 0.9
    in
    if facingAway then
        { throttle = 0
        , brake = 0.85
        , steer =
            if angleErr > 0 then
                -1.0

            else
                1.0
        , handbrake = False
        }

    else
        let
            steerGain =
                case profile.difficulty of
                    Easy ->
                        2.45

                    Medium ->
                        2.75

                    Hard ->
                        3.05

            steer =
                clamp -1.0 1.0 (angleErr * steerGain)

            brakeMargin =
                case profile.difficulty of
                    Easy ->
                        18.0

                    Medium ->
                        22.0

                    Hard ->
                        26.0

            tooFast =
                car.speed > targetSpeed + brakeMargin
                    || (abs angleErr > 0.72 && car.speed > targetSpeed * 0.84)

            ( throttle, brake ) =
                if tooFast then
                    ( 0.0
                    , clamp 0.25 1.0 ((car.speed - targetSpeed) / 100.0 + abs angleErr * 0.45)
                    )

                else if abs angleErr > 0.55 then
                    ( clamp 0.42 0.92 (1.0 - abs angleErr * 0.45)
                    , 0.0
                    )

                else if profile.difficulty == Hard && car.tireLoad > 0.74 then
                    -- Hard AI feathers throttle right at the traction limit instead of sliding wide
                    ( 0.76, 0.0 )

                else
                    ( clamp 0.62 1.0 profile.skill
                    , 0.0
                    )
        in
        { neutralInput
            | throttle = throttle
            , brake = brake
            , steer = steer
            , handbrake = abs angleErr > 1.15 && car.speed > 170.0
        }


{-| Compute inside-apex lateral target offset for Medium and Hard AI.
Right-hand turn (positive cross product) shifts toward +normal (inside right);
left-hand turn shifts toward -normal (inside left).
-}
computeApexOffset : Track -> Difficulty -> { x : Float, y : Float } -> { x : Float, y : Float } -> Float -> Float
computeApexOffset track diff curTan farTan curv =
    let
        bias =
            case diff of
                Easy ->
                    0.0

                Medium ->
                    0.46

                Hard ->
                    0.74

        cross =
            curTan.x * farTan.y - curTan.y * farTan.x

        turnStrength =
            clamp 0.0 1.0 (abs cross * 2.2 + curv * 1.4)
    in
    if bias <= 0 || turnStrength < 0.15 then
        0.0

    else if cross >= 0 then
        track.roadHalfWidth * bias * turnStrength

    else
        -(track.roadHalfWidth * bias * turnStrength)


computeAvoidanceOffset : Track -> Float -> Car -> List Car -> Float
computeAvoidanceOffset track lookDist me allCars =
    let
        fwdX =
            cos me.angle

        fwdY =
            sin me.angle

        rightX =
            -fwdY

        rightY =
            fwdX

        step other best =
            if other.id == me.id then
                best

            else
                let
                    dx =
                        other.pos.x - me.pos.x

                    dy =
                        other.pos.y - me.pos.y

                    fwdDist =
                        dx * fwdX + dy * fwdY

                    latDist =
                        dx * rightX + dy * rightY
                in
                if fwdDist > 12.0 && fwdDist < lookDist && abs latDist < 28.0 then
                    let
                        nudge =
                            if latDist >= 0 then
                                -(30.0 - abs latDist)

                            else
                                30.0 - abs latDist
                    in
                    best + nudge * 0.95

                else
                    best
    in
    clamp -(track.roadHalfWidth * 0.62) (track.roadHalfWidth * 0.62) (List.foldl step 0.0 allCars)
