module Racing.Ai exposing (computeInput, computeInputWithQuery)

{-| Pure racing AI controller.

AI drivers emit the exact same `ControlInput` record as a human player and run
through the exact same physics engine, surfaces, and collisions.

-}

import Racing.Model
    exposing
        ( AiProfile
        , Car
        , ControlInput
        , Surface(..)
        , Track
        , Vec2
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
        followLine track query allCars { profile | skill = 0.45 } car

    else
        followLine track query allCars profile car


followLine : Track -> Track.SurfaceQuery -> List Car -> AiProfile -> Car -> ControlInput
followLine track query allCars profile car =
    let
        -- Dynamic lookahead distance scales with speed
        lookahead =
            clamp 46.0 145.0 (car.speed * 0.34 + 30.0)

        -- Avoid nearby cars immediately ahead by gently shifting lateral line
        avoidOffset =
            computeAvoidanceOffset track car allCars

        targetOffset =
            clamp -(track.roadHalfWidth * 0.65)
                (track.roadHalfWidth * 0.65)
                (profile.lineOffset + avoidOffset)

        targetSample =
            Track.pointAtDist track (query.trackDist + lookahead)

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

        -- Check upcoming corner severity at two lookahead distances for realistic braking
        nearSample =
            Track.pointAtDist track (query.trackDist + 35.0)

        farSample =
            Track.pointAtDist track (query.trackDist + lookahead * 1.15)

        cornerFactor =
            min query.segment.targetSpeedFactor
                (min nearSample.segment.targetSpeedFactor farSample.segment.targetSpeedFactor)

        -- Vehicles with higher grip/downforce can carry more corner speed
        gripBonus =
            clamp 0.84 1.18 ((car.spec.lateralGrip + car.spec.downforceGrip * 170.0) / 430.0)

        offTrackCaution =
            case car.surface of
                Sand ->
                    0.75

                Grass ->
                    0.82

                _ ->
                    1.0

        -- Ease off slightly if tires are losing traction in a long turn
        tractionMod =
            if car.tireLoad > 0.65 then
                0.84

            else
                1.0

        targetSpeed =
            car.spec.maxSpeed
                * clamp 0.32 1.0 (cornerFactor * gripBonus * profile.skill * offTrackCaution * tractionMod)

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
            steer =
                clamp -1.0 1.0 (angleErr * 2.45)

            tooFast =
                car.speed > targetSpeed + 18.0 || (abs angleErr > 0.72 && car.speed > targetSpeed * 0.82)

            ( throttle, brake ) =
                if tooFast then
                    ( 0.0
                    , clamp 0.25 1.0 ((car.speed - targetSpeed) / 110.0 + abs angleErr * 0.45)
                    )

                else if abs angleErr > 0.55 then
                    ( clamp 0.35 0.85 (1.0 - abs angleErr * 0.5)
                    , 0.0
                    )

                else
                    ( clamp 0.6 1.0 profile.skill
                    , 0.0
                    )
        in
        { neutralInput
            | throttle = throttle
            , brake = brake
            , steer = steer
            , handbrake = abs angleErr > 1.15 && car.speed > 170.0
        }


computeAvoidanceOffset : Track -> Car -> List Car -> Float
computeAvoidanceOffset track me allCars =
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
                if fwdDist > 12.0 && fwdDist < 85.0 && abs latDist < 26.0 then
                    let
                        nudge =
                            if latDist >= 0 then
                                -(28.0 - abs latDist)

                            else
                                28.0 - abs latDist
                    in
                    best + nudge * 0.9

                else
                    best
    in
    clamp -(track.roadHalfWidth * 0.55) (track.roadHalfWidth * 0.55) (List.foldl step 0.0 allCars)
