module Racing.View exposing (view)

{-| Retro top-down SVG renderer and arcade garage / HUD UI.

All SVG/Html code is isolated in this module so the core racing simulation
remains completely platform-independent.

-}

import Html exposing (Html, button, div, h1, h2, span, table, tbody, td, text, th, thead, tr)
import Html.Attributes as Attr exposing (style)
import Html.Events as Events
import Json.Decode as Decode
import Racing.Game as Game
import Racing.Model
    exposing
        ( CameraMode(..)
        , Car
        , DriverKind(..)
        , Model
        , Msg(..)
        , PartId(..)
        , Particle
        , RacePhase(..)
        , SandTrap
        , Screen(..)
        , SkidMark
        , Surface(..)
        , Track
        , TrackId(..)
        , TrackSegment
        , Upgrades
        , Vec2
        , VehicleId(..)
        , allParts
        , allTracks
        , allVehicles
        , maxUpgradeLevel
        , partDescription
        , partName
        , surfaceName
        , vehicleName
        )
import Racing.Track as Track
import Racing.Vehicle as Vehicle
import Html.Lazy as Lazy
import Svg exposing (Svg)
import Svg.Attributes as SAttr


view : Model -> Html Msg
view model =
    div
        [ style "min-height" "100vh"
        , style "background" "#0b1120"
        , style "color" "#e2e8f0"
        , style "font-family" "'Segoe UI', system-ui, -apple-system, sans-serif"
        , style "user-select" "none"
        , style "box-sizing" "border-box"
        ]
        [ case model.screen of
            SetupScreen ->
                viewSetup model

            RaceScreen ->
                viewRace model
        ]



-- SETUP SCREEN (SINGLE RACE GARAGE) -------------------------------------------


viewSetup : Model -> Html Msg
viewSetup model =
    let
        spec =
            Vehicle.applyUpgrades model.selectedVehicle model.upgrades

        ratings =
            Vehicle.statRatings spec
    in
    div
        [ style "max-width" "1240px"
        , style "margin" "0 auto"
        , style "padding" "20px 24px 32px"
        ]
        [ -- Title banner
          div
            [ style "display" "flex"
            , style "align-items" "center"
            , style "justify-content" "space-between"
            , style "flex-wrap" "wrap"
            , style "gap" "12px"
            , style "margin-bottom" "20px"
            , style "border-bottom" "2px solid #1e293b"
            , style "padding-bottom" "14px"
            ]
            [ div []
                [ div
                    [ style "display" "flex"
                    , style "align-items" "center"
                    , style "gap" "12px"
                    ]
                    [ span
                        [ style "background" "#ef4444"
                        , style "color" "#fff"
                        , style "font-weight" "900"
                        , style "font-size" "11px"
                        , style "letter-spacing" "1.4px"
                        , style "padding" "3px 8px"
                        , style "border-radius" "4px"
                        ]
                        [ text "SINGLE RACE" ]
                    , h1
                        [ style "margin" "0"
                        , style "font-size" "26px"
                        , style "font-weight" "900"
                        , style "letter-spacing" "1.5px"
                        , style "color" "#f8fafc"
                        ]
                        [ text "ELM RACING 2D" ]
                    ]
                , div
                    [ style "font-size" "13px"
                    , style "color" "#94a3b8"
                    , style "margin-top" "4px"
                    ]
                    [ text "Retro top-down racer · Distinct surfaces (asphalt, curbs, grass, sand, bands) · Car & barrier physics" ]
                ]
            , button
                [ Events.onClick StartRace
                , style "background" "linear-gradient(135deg, #22c55e, #16a34a)"
                , style "color" "#052e16"
                , style "border" "none"
                , style "border-radius" "8px"
                , style "padding" "12px 28px"
                , style "font-size" "16px"
                , style "font-weight" "900"
                , style "letter-spacing" "1px"
                , style "cursor" "pointer"
                , style "box-shadow" "0 4px 18px rgba(34,197,94,0.35)"
                ]
                [ text "START RACE ▶" ]
            ]
        , -- Main 3-column garage grid
          div
            [ style "display" "grid"
            , style "grid-template-columns" "repeat(auto-fit, minmax(320px, 1fr))"
            , style "gap" "18px"
            , style "align-items" "start"
            ]
            [ viewTrackPanel model
            , viewVehiclePanel model spec ratings
            , viewUpgradePanel model
            ]
        , -- Bottom quick controls hint
          div
            [ style "margin-top" "18px"
            , style "background" "#111c33"
            , style "border" "1px solid #1e293b"
            , style "border-radius" "8px"
            , style "padding" "10px 16px"
            , style "display" "flex"
            , style "flex-wrap" "wrap"
            , style "gap" "18px"
            , style "justify-content" "center"
            , style "font-size" "12px"
            , style "color" "#94a3b8"
            ]
            [ keyHint "W / ↑" "Accelerate"
            , keyHint "S / ↓" "Brake / Reverse"
            , keyHint "A D / ← →" "Steer"
            , keyHint "SPACE" "Handbrake Drift"
            , keyHint "C" "Toggle Camera"
            , keyHint "P / R" "Pause / Restart"
            ]
        ]


keyHint : String -> String -> Html msg
keyHint k label =
    span [ style "display" "inline-flex", style "align-items" "center", style "gap" "6px" ]
        [ span
            [ style "background" "#1e293b"
            , style "border" "1px solid #334155"
            , style "border-radius" "4px"
            , style "padding" "2px 6px"
            , style "font-family" "monospace"
            , style "font-weight" "700"
            , style "color" "#f8fafc"
            ]
            [ text k ]
        , text label
        ]


panelBox : String -> List (Html Msg) -> Html Msg
panelBox title children =
    div
        [ style "background" "#111c33"
        , style "border" "1px solid #1e293b"
        , style "border-radius" "12px"
        , style "padding" "16px"
        ]
        (h2
            [ style "margin" "0 0 12px 0"
            , style "font-size" "13px"
            , style "font-weight" "800"
            , style "letter-spacing" "1.4px"
            , style "text-transform" "uppercase"
            , style "color" "#38bdf8"
            ]
            [ text title ]
            :: children
        )


viewTrackPanel : Model -> Html Msg
viewTrackPanel model =
    panelBox "1. Choose Track (3 Circuits)"
        [ div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
            (List.map (viewTrackCard model.selectedTrack) allTracks)
        , div
            [ style "margin-top" "14px"
            , style "padding-top" "12px"
            , style "border-top" "1px solid #1e293b"
            , style "display" "flex"
            , style "justify-content" "space-between"
            , style "gap" "10px"
            , style "flex-wrap" "wrap"
            ]
            [ div []
                [ div [ style "font-size" "11px", style "color" "#94a3b8", style "margin-bottom" "6px", style "font-weight" "700" ]
                    [ text "RACE LAPS" ]
                , div [ style "display" "flex", style "gap" "6px" ]
                    (List.map
                        (\n ->
                            pillButton (model.totalLaps == n) (SetLaps n) (String.fromInt n)
                        )
                        [ 3, 5, 8 ]
                    )
                ]
            , div []
                [ div [ style "font-size" "11px", style "color" "#94a3b8", style "margin-bottom" "6px", style "font-weight" "700" ]
                    [ text "OPPONENTS" ]
                , div [ style "display" "flex", style "gap" "6px" ]
                    (List.map
                        (\( n, lbl ) ->
                            pillButton (model.aiCount == n) (SetAiCount n) lbl
                        )
                        [ ( 0, "Solo" ), ( 3, "3 AI" ), ( 5, "5 AI" ) ]
                    )
                ]
            ]
        ]


viewTrackCard : TrackId -> TrackId -> Html Msg
viewTrackCard selected tid =
    let
        tr =
            Track.getTrack tid

        isSelected =
            selected == tid

        diffColor =
            case tid of
                SunsetSpeedway ->
                    "#22c55e"

                ApexCircuit ->
                    "#f59e0b"

                CanyonClub ->
                    "#ef4444"
    in
    div
        [ Events.onClick (SelectTrack tid)
        , style "display" "flex"
        , style "align-items" "center"
        , style "gap" "12px"
        , style "padding" "10px"
        , style "border-radius" "8px"
        , style "cursor" "pointer"
        , style "background"
            (if isSelected then
                "#1e293b"

             else
                "#0f172a"
            )
        , style "border"
            (if isSelected then
                "2px solid #38bdf8"

             else
                "1px solid #1e293b"
            )
        ]
        [ div
            [ style "width" "112px"
            , style "height" "78px"
            , style "flex-shrink" "0"
            , style "background" "#1b361a"
            , style "border-radius" "6px"
            , style "overflow" "hidden"
            , style "border" "1px solid #334155"
            ]
            [ viewTrackPreviewSvg tr ]
        , div [ style "flex" "1", style "min-width" "0" ]
            [ div [ style "display" "flex", style "align-items" "center", style "justify-content" "space-between", style "gap" "6px" ]
                [ span [ style "font-weight" "800", style "font-size" "14px", style "color" "#f8fafc" ]
                    [ text tr.name ]
                , span
                    [ style "font-size" "10px"
                    , style "font-weight" "800"
                    , style "padding" "2px 6px"
                    , style "border-radius" "4px"
                    , style "background" diffColor
                    , style "color" "#090d16"
                    ]
                    [ text tr.difficulty ]
                ]
            , div [ style "font-size" "11px", style "color" "#94a3b8", style "margin-top" "4px", style "line-height" "1.35" ]
                [ text tr.subtitle ]
            , div [ style "font-size" "10px", style "color" "#64748b", style "margin-top" "5px", style "font-family" "monospace" ]
                [ text ("Length " ++ String.fromInt (round (tr.totalLength / 10)) ++ "m · Asphalt, Curbs, Grass, Sand") ]
            ]
        ]


viewTrackPreviewSvg : Track -> Svg msg
viewTrackPreviewSvg tr =
    let
        w =
            tr.boundsMaxX - tr.boundsMinX

        h =
            tr.boundsMaxY - tr.boundsMinY

        vb =
            num tr.boundsMinX ++ " " ++ num tr.boundsMinY ++ " " ++ num w ++ " " ++ num h

        pathD =
            trackCenterlinePath tr
    in
    Svg.svg
        [ SAttr.viewBox vb
        , SAttr.width "100%"
        , SAttr.height "100%"
        ]
        ([ Svg.path
            [ SAttr.d pathD
            , SAttr.fill "none"
            , SAttr.stroke "#36682c"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0))
            , SAttr.strokeLinejoin "round"
            ]
            []
         ]
            ++ List.map
                (\trap ->
                    Svg.line
                        [ SAttr.x1 (num trap.x1)
                        , SAttr.y1 (num trap.y1)
                        , SAttr.x2 (num trap.x2)
                        , SAttr.y2 (num trap.y2)
                        , SAttr.stroke "#d9b87a"
                        , SAttr.strokeWidth (num (trap.radius * 2.0))
                        , SAttr.strokeLinecap "round"
                        ]
                        []
                )
                tr.sandTraps
            ++ [ Svg.path
                    [ SAttr.d pathD
                    , SAttr.fill "none"
                    , SAttr.stroke "#e2e8f0"
                    , SAttr.strokeWidth (num (tr.roadHalfWidth * 2.0 + 16))
                    , SAttr.strokeLinejoin "round"
                    , SAttr.opacity "0.25"
                    ]
                    []
               , Svg.path
                    [ SAttr.d pathD
                    , SAttr.fill "none"
                    , SAttr.stroke "#334155"
                    , SAttr.strokeWidth (num (tr.roadHalfWidth * 2.0))
                    , SAttr.strokeLinejoin "round"
                    ]
                    []
               , Svg.path
                    [ SAttr.d pathD
                    , SAttr.fill "none"
                    , SAttr.stroke "#94a3b8"
                    , SAttr.strokeWidth "10"
                    , SAttr.strokeDasharray "18 18"
                    , SAttr.strokeLinejoin "round"
                    ]
                    []
               ]
        )


viewVehiclePanel : Model -> Racing.Model.VehicleSpec -> Vehicle.StatRatings -> Html Msg
viewVehiclePanel model spec ratings =
    panelBox "2. Choose Vehicle (3 Classes)"
        [ div [ style "display" "flex", style "flex-direction" "column", style "gap" "8px" ]
            (List.map (viewVehicleCard model.selectedVehicle) allVehicles)
        , div
            [ style "margin-top" "14px"
            , style "padding-top" "12px"
            , style "border-top" "1px solid #1e293b"
            ]
            [ div
                [ style "display" "flex"
                , style "justify-content" "space-between"
                , style "align-items" "baseline"
                , style "margin-bottom" "8px"
                ]
                [ span [ style "font-size" "11px", style "font-weight" "800", style "color" "#94a3b8", style "letter-spacing" "0.8px" ]
                    [ text "EFFECTIVE SPECS (WITH UPGRADES)" ]
                , span [ style "font-family" "monospace", style "font-size" "12px", style "color" "#fde047", style "font-weight" "700" ]
                    [ text (String.fromInt ratings.topSpeedKmh ++ " km/h · " ++ String.fromInt (round (spec.mass * 500)) ++ " kg") ]
                ]
            , statBar "Top Speed" ratings.topSpeed "#ef4444"
            , statBar "Acceleration" ratings.accel "#f97316"
            , statBar "Corner Grip" ratings.grip "#22c55e"
            , statBar "Braking" ratings.brakes "#38bdf8"
            , statBar "Handling" ratings.handling "#a855f7"
            ]
        ]


viewVehicleCard : VehicleId -> VehicleId -> Html Msg
viewVehicleCard selected vid =
    let
        isSelected =
            selected == vid

        ( col, acc ) =
            Vehicle.vehicleColors vid

        base =
            Vehicle.baseSpec vid
    in
    div
        [ Events.onClick (SelectVehicle vid)
        , style "display" "flex"
        , style "align-items" "center"
        , style "gap" "12px"
        , style "padding" "10px"
        , style "border-radius" "8px"
        , style "cursor" "pointer"
        , style "background"
            (if isSelected then
                "#1e293b"

             else
                "#0f172a"
            )
        , style "border"
            (if isSelected then
                "2px solid #38bdf8"

             else
                "1px solid #1e293b"
            )
        ]
        [ div
            [ style "width" "84px"
            , style "height" "56px"
            , style "flex-shrink" "0"
            , style "background" "#1b2434"
            , style "border-radius" "8px"
            , style "display" "flex"
            , style "align-items" "center"
            , style "justify-content" "center"
            , style "border" "1px solid #334155"
            ]
            [ Svg.svg [ SAttr.viewBox "-26 -16 52 32", SAttr.width "78", SAttr.height "48" ]
                [ renderCarChassis vid col acc
                , renderCarFrontWheels vid 0
                ]
            ]
        , div [ style "flex" "1" ]
            [ div [ style "display" "flex", style "justify-content" "space-between", style "align-items" "center" ]
                [ span [ style "font-weight" "800", style "font-size" "14px", style "color" "#f8fafc" ]
                    [ text (vehicleName vid) ]
                , span [ style "font-size" "11px", style "color" "#94a3b8" ]
                    [ text base.tagline ]
                ]
            , div [ style "font-size" "11px", style "color" "#94a3b8", style "margin-top" "3px", style "line-height" "1.35" ]
                [ text (Vehicle.vehicleSummary vid) ]
            ]
        ]


statBar : String -> Int -> String -> Html msg
statBar label value color =
    div [ style "margin-bottom" "7px" ]
        [ div
            [ style "display" "flex"
            , style "justify-content" "space-between"
            , style "font-size" "11px"
            , style "margin-bottom" "3px"
            ]
            [ span [ style "color" "#cbd5e1" ] [ text label ]
            , span [ style "font-family" "monospace", style "color" "#f8fafc", style "font-weight" "700" ]
                [ text (String.fromInt value) ]
            ]
        , div
            [ style "height" "7px"
            , style "background" "#0f172a"
            , style "border-radius" "4px"
            , style "overflow" "hidden"
            , style "border" "1px solid #1e293b"
            ]
            [ div
                [ style "height" "100%"
                , style "width" (String.fromInt (clamp 0 100 value) ++ "%")
                , style "background" color
                , style "transition" "width 0.15s ease"
                ]
                []
            ]
        ]


viewUpgradePanel : Model -> Html Msg
viewUpgradePanel model =
    let
        totalLvls =
            model.upgrades.engine
                + model.upgrades.tires
                + model.upgrades.brakes
                + model.upgrades.aero
    in
    panelBox ("3. Upgrades (4 Parts × 5 Levels · " ++ String.fromInt totalLvls ++ "/20)")
        [ div [ style "display" "flex", style "gap" "6px", style "flex-wrap" "wrap", style "margin-bottom" "12px" ]
            (List.map
                (\( lbl, preset ) ->
                    pillButton (model.upgrades == preset) (ApplyUpgradePreset preset) lbl
                )
                Vehicle.upgradePresets
            )
        , div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
            (List.map (viewPartRow model.upgrades) allParts)
        , div
            [ style "margin-top" "14px"
            , style "padding" "10px"
            , style "background" "#0f172a"
            , style "border" "1px solid #1e293b"
            , style "border-radius" "8px"
            , style "font-size" "11px"
            , style "color" "#94a3b8"
            , style "line-height" "1.45"
            ]
            [ div [ style "font-weight" "800", style "color" "#e2e8f0", style "margin-bottom" "4px" ]
                [ text "SURFACE PHYSICS QUICK GUIDE" ]
            , div [] [ text "• Asphalt: full grip, fastest braking & cornering" ]
            , div [] [ text "• Red/White Curbs: slight grip drop + rumble" ]
            , div [] [ text "• Grass: slippery & drags speed down" ]
            , div [] [ text "• Sand Traps: heavy drag & poor traction" ]
            , div [] [ text "• Traction: long, fast turns saturate grip → lift or upgrade Tires/Aero" ]
            , div [] [ text "• Bands / Cars: bounce, wall-scrape & spin reaction" ]
            ]
        ]


viewPartRow : Upgrades -> PartId -> Html Msg
viewPartRow upgrades part =
    let
        lvl =
            Vehicle.getUpgradeLevel part upgrades
    in
    div
        [ style "background" "#0f172a"
        , style "border" "1px solid #1e293b"
        , style "border-radius" "8px"
        , style "padding" "10px 12px"
        ]
        [ div
            [ style "display" "flex"
            , style "justify-content" "space-between"
            , style "align-items" "center"
            , style "margin-bottom" "6px"
            ]
            [ div []
                [ span [ style "font-weight" "800", style "font-size" "13px", style "color" "#f8fafc" ]
                    [ text (partName part) ]
                , span [ style "font-size" "11px", style "color" "#64748b", style "margin-left" "8px" ]
                    [ text (partDescription part) ]
                ]
            , span
                [ style "font-family" "monospace"
                , style "font-size" "11px"
                , style "font-weight" "800"
                , style "color"
                    (if lvl == maxUpgradeLevel then
                        "#fde047"

                     else
                        "#38bdf8"
                    )
                ]
                [ text (Vehicle.partTierLabel lvl) ]
            ]
        , div [ style "display" "flex", style "align-items" "center", style "gap" "6px" ]
            [ stepButton "-" (lvl > 0) (StepUpgrade part -1)
            , div [ style "display" "flex", style "flex" "1", style "gap" "4px" ]
                (List.range 1 maxUpgradeLevel
                    |> List.map
                        (\tier ->
                            div
                                [ Events.onClick (SetUpgrade part tier)
                                , style "flex" "1"
                                , style "height" "16px"
                                , style "border-radius" "3px"
                                , style "cursor" "pointer"
                                , style "background"
                                    (if tier <= lvl then
                                        if tier == maxUpgradeLevel then
                                            "#eab308"

                                        else
                                            "#22c55e"

                                     else
                                        "#1e293b"
                                    )
                                , style "border" "1px solid #334155"
                                ]
                                []
                        )
                )
            , stepButton "+" (lvl < maxUpgradeLevel) (StepUpgrade part 1)
            ]
        ]


stepButton : String -> Bool -> Msg -> Html Msg
stepButton label enabled msg =
    button
        [ Events.onClick msg
        , Attr.disabled (not enabled)
        , style "width" "26px"
        , style "height" "24px"
        , style "border-radius" "5px"
        , style "border" "1px solid #334155"
        , style "background"
            (if enabled then
                "#1e293b"

             else
                "#0b1120"
            )
        , style "color"
            (if enabled then
                "#f8fafc"

             else
                "#475569"
            )
        , style "font-weight" "900"
        , style "cursor"
            (if enabled then
                "pointer"

             else
                "default"
            )
        ]
        [ text label ]


pillButton : Bool -> Msg -> String -> Html Msg
pillButton active msg label =
    button
        [ Events.onClick msg
        , style "padding" "5px 10px"
        , style "border-radius" "6px"
        , style "font-size" "11px"
        , style "font-weight" "700"
        , style "cursor" "pointer"
        , style "border"
            (if active then
                "1px solid #38bdf8"

             else
                "1px solid #334155"
            )
        , style "background"
            (if active then
                "#0284c7"

             else
                "#0f172a"
            )
        , style "color"
            (if active then
                "#ffffff"

             else
                "#cbd5e1"
            )
        ]
        [ text label ]



-- RACE SCREEN -----------------------------------------------------------------


viewRace : Model -> Html Msg
viewRace model =
    let
        player =
            Game.humanCar model

        posRank =
            Game.playerPosition model

        totalCars =
            List.length model.cars
    in
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "height" "100vh"
        , style "overflow" "hidden"
        , style "background" "#090f1a"
        ]
        [ viewHudBar model player posRank totalCars
        , div
            [ style "position" "relative"
            , style "flex" "1"
            , style "overflow" "hidden"
            , style "background" "#1b361a"
            ]
            [ viewTrackViewport model
            , viewMinimapOverlay model
            , viewPhaseOverlay model
            , if model.paused then
                viewPauseOverlay

              else
                text ""
            , if model.showTouchControls then
                viewTouchControls model

              else
                text ""
            ]
        ]


viewHudBar : Model -> Maybe Car -> Int -> Int -> Html Msg
viewHudBar model maybePlayer rank totalCars =
    let
        ( lapNum, curTime, bestTime, speedKmh, surf, slip, tireLoad ) =
            case maybePlayer of
                Just p ->
                    ( p.lap
                    , p.currentLapTime
                    , p.bestLapTime
                    , round (p.speed * 0.48)
                    , p.surface
                    , p.slipRatio
                    , p.tireLoad
                    )

                Nothing ->
                    ( 1, 0, Nothing, 0, Asphalt, 0, 0 )

        gripPct =
            -- Quantize to 5% buckets so Lazy.lazy3 skips HUD updates when steady
            (round ((1.0 - clamp 0.0 1.0 tireLoad) * 20.0)) * 5

        ( gripLabel, gripColor ) =
            if tireLoad > 0.54 || slip > 0.48 then
                ( "SLIP " ++ String.fromInt gripPct ++ "%", "#ef4444" )

            else if tireLoad > 0.28 then
                ( String.fromInt gripPct ++ "%", "#f59e0b" )

            else
                ( String.fromInt gripPct ++ "%", "#22c55e" )

        ( surfBg, surfFg ) =
            case surf of
                Asphalt ->
                    ( "#334155", "#f8fafc" )

                Curb ->
                    ( "#dc2626", "#ffffff" )

                Grass ->
                    ( "#15803d", "#dcfce7" )

                Sand ->
                    ( "#ca8a04", "#fef9c3" )

                Barrier ->
                    ( "#991b1b", "#fee2e2" )
    in
    div
        [ style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "space-between"
        , style "flex-wrap" "wrap"
        , style "gap" "10px"
        , style "padding" "8px 14px"
        , style "background" "#0f172a"
        , style "border-bottom" "2px solid #1e293b"
        ]
        [ -- Telemetry left (each badge lazy-cached so unchanged DOM nodes skip style updates)
          div [ style "display" "flex", style "align-items" "center", style "gap" "14px", style "flex-wrap" "wrap" ]
            [ Lazy.lazy3 hudBadge "POS" ("P" ++ String.fromInt rank ++ "/" ++ String.fromInt totalCars) "#fde047"
            , Lazy.lazy3 hudBadge "LAP" (String.fromInt lapNum ++ "/" ++ String.fromInt model.totalLaps) "#38bdf8"
            , Lazy.lazy3 hudBadge "TIME" (Game.formatTime curTime) "#f8fafc"
            , Lazy.lazy3 hudBadge "BEST" (Maybe.map Game.formatTime bestTime |> Maybe.withDefault "--:--.--") "#22c55e"
            , Lazy.lazy3 hudBadge "SPEED" (String.fromInt speedKmh ++ " km/h") "#f97316"
            , Lazy.lazy3 hudBadge "GRIP" gripLabel gripColor
            , Lazy.lazy3 hudBadge
                "FPS"
                (String.fromInt model.fps)
                (if model.fps >= 54 then
                    "#22c55e"

                 else if model.fps >= 40 then
                    "#f59e0b"

                 else
                    "#ef4444"
                )
            , Lazy.lazy3 viewSurfacePill surfBg surfFg (surfaceName surf ++ (if slip > 0.55 then " · DRIFT" else ""))
            ]
        , -- Buttons right (cached via Lazy so static button styles are not re-applied every frame)
          Lazy.lazy2 viewHudButtons model.cameraMode model.showTouchControls
        ]


viewHudButtons : CameraMode -> Bool -> Html Msg
viewHudButtons camMode showTouch =
    div [ style "display" "flex", style "align-items" "center", style "gap" "6px" ]
        [ hudActionBtn
            (case camMode of
                FollowCam ->
                    "Cam: Follow (C)"

                OverviewCam ->
                    "Cam: Full (C)"
            )
            ToggleCamera
        , hudActionBtn
            (if showTouch then
                "Touch: ON"

             else
                "Touch: OFF"
            )
            ToggleTouchControls
        , hudActionBtn "Pause (P)" TogglePause
        , hudActionBtn "Restart (R)" RestartRace
        , hudActionBtn "Garage (Esc)" BackToSetup
        ]


hudBadge : String -> String -> String -> Html msg
hudBadge label val color =
    div [ style "display" "flex", style "flex-direction" "column", style "line-height" "1.1" ]
        [ span [ style "font-size" "9px", style "font-weight" "800", style "color" "#64748b", style "letter-spacing" "0.9px" ]
            [ text label ]
        , span [ style "font-family" "monospace", style "font-size" "15px", style "font-weight" "900", style "color" color ]
            [ text val ]
        ]


viewSurfacePill : String -> String -> String -> Html msg
viewSurfacePill bg fg label =
    span
        [ style "padding" "4px 9px"
        , style "border-radius" "5px"
        , style "font-family" "monospace"
        , style "font-size" "11px"
        , style "font-weight" "900"
        , style "background" bg
        , style "color" fg
        ]
        [ text label ]


hudActionBtn : String -> Msg -> Html Msg
hudActionBtn label msg =
    button
        [ Events.onClick msg
        , style "background" "#1e293b"
        , style "color" "#e2e8f0"
        , style "border" "1px solid #334155"
        , style "border-radius" "6px"
        , style "padding" "5px 9px"
        , style "font-size" "11px"
        , style "font-weight" "700"
        , style "cursor" "pointer"
        ]
        [ text label ]



-- MAIN SVG WORLD VIEWPORT -----------------------------------------------------


followCamScale : Float
followCamScale =
    1.6


viewTrackViewport : Model -> Html Msg
viewTrackViewport model =
    let
        tr =
            model.track

        gantryState =
            case model.phase of
                Countdown rem ->
                    clamp 0 3 (4 - ceiling rem)

                Racing ->
                    4

                Finished ->
                    5

        dynamicNodes =
            [ -- Batched tire skidmarks (3 <path> elements total)
              renderSkidMarksBatched model.skidMarks

            -- Particles (dust, smoke, collision sparks)
            , Svg.g [] (List.map renderParticle model.particles)

            -- Racing Vehicles (stable order with player last so always clearly visible)
            , Svg.g []
                (case model.cars of
                    player :: rest ->
                        List.map renderCar rest ++ [ renderCar player ]

                    [] ->
                        []
                )

            -- Cached overhead Start/Finish Gantry (only updates when light state changes)
            , Lazy.lazy2 renderStartGantry tr gantryState
            ]
    in
    case model.cameraMode of
        FollowCam ->
            let
                -- Layer 1: Static track <svg> rendered ONCE at native 1.6x scale and panned
                -- via HTML CSS translate3d() so Chromium GPU-composites it with zero repaints!
                tx =
                    -(model.cameraPos.x - tr.boundsMinX) * followCamScale

                ty =
                    -(model.cameraPos.y - tr.boundsMinY) * followCamScale

                orderedCars =
                    case model.cars of
                        player :: rest ->
                            rest ++ [ player ]

                        [] ->
                            []

                hasFx =
                    not (List.isEmpty model.skidMarks) || not (List.isEmpty model.particles)
            in
            div
                [ style "position" "relative"
                , style "width" "100%"
                , style "height" "100%"
                , style "overflow" "hidden"
                , style "background" "#224620"
                ]
                [ -- Centered anchor (0,0) = exact center of viewport at any window size
                  div
                    [ style "position" "absolute"
                    , style "left" "50%"
                    , style "top" "50%"
                    , style "width" "0"
                    , style "height" "0"
                    ]
                    [ -- Layer 1: GPU-composited static track layer (zero SVG repaints on camera move!)
                      div
                        [ style "position" "absolute"
                        , style "left" "0"
                        , style "top" "0"
                        , style "will-change" "transform"
                        , style "transform" ("translate3d(" ++ num2 tx ++ "px," ++ num2 ty ++ "px,0)")
                        ]
                        [ Lazy.lazy renderStaticTrackLayer tr ]

                    -- Layer 2: Lightweight skidmarks + particles SVG (only active when fx exist)
                    , if hasFx then
                        Svg.svg
                            [ SAttr.width "1280"
                            , SAttr.height "800"
                            , SAttr.viewBox "-400 -250 800 500"
                            , style "position" "absolute"
                            , style "left" "-640px"
                            , style "top" "-400px"
                            , style "pointer-events" "none"
                            , style "display" "block"
                            ]
                            [ Svg.g
                                [ SAttr.transform ("translate(" ++ num2 -model.cameraPos.x ++ "," ++ num2 -model.cameraPos.y ++ ")") ]
                                [ renderSkidMarksBatched model.skidMarks
                                , Svg.g [] (List.map renderParticle model.particles)
                                ]
                            ]

                      else
                        text ""

                    -- Layer 3: Individual GPU-composited car sprites (80x80 at exact 1.6x scale)
                    , div [ style "position" "absolute", style "left" "0", style "top" "0", style "pointer-events" "none" ]
                        (List.map (renderFollowCar model.cameraPos) orderedCars)

                    -- Layer 4: GPU-composited overhead Start/Finish Gantry (cars race underneath!)
                    , div
                        [ style "position" "absolute"
                        , style "left" "0"
                        , style "top" "0"
                        , style "pointer-events" "none"
                        , style "will-change" "transform"
                        , style "transform" ("translate3d(" ++ num2 tx ++ "px," ++ num2 ty ++ "px,0)")
                        ]
                        [ Lazy.lazy2 renderStartGantryLayer tr gantryState ]
                    ]
                ]

        OverviewCam ->
            let
                w =
                    tr.boundsMaxX - tr.boundsMinX

                h =
                    tr.boundsMaxY - tr.boundsMinY

                viewBoxStr =
                    num tr.boundsMinX ++ " " ++ num tr.boundsMinY ++ " " ++ num w ++ " " ++ num h
            in
            Svg.svg
                [ SAttr.viewBox viewBoxStr
                , SAttr.width "100%"
                , SAttr.height "100%"
                , SAttr.preserveAspectRatio "xMidYMid meet"
                , style "display" "block"
                ]
                (Lazy.lazy renderStaticTrack tr :: dynamicNodes)


renderStaticTrackLayer : Track -> Html msg
renderStaticTrackLayer tr =
    let
        w =
            tr.boundsMaxX - tr.boundsMinX

        h =
            tr.boundsMaxY - tr.boundsMinY

        pxW =
            num (w * followCamScale)

        pxH =
            num (h * followCamScale)

        vb =
            num tr.boundsMinX ++ " " ++ num tr.boundsMinY ++ " " ++ num w ++ " " ++ num h
    in
    Svg.svg
        [ SAttr.width pxW
        , SAttr.height pxH
        , SAttr.viewBox vb
        , style "display" "block"
        ]
        [ renderStaticTrack tr ]


renderStartGantryLayer : Track -> Int -> Html msg
renderStartGantryLayer tr gantryState =
    let
        sample =
            Track.pointAtDist tr 0.0

        span =
            tr.roadHalfWidth + 32.0

        boxSize =
            span * 2.0

        pxSize =
            num (boxSize * followCamScale)

        leftPx =
            num ((sample.pos.x - tr.boundsMinX - span) * followCamScale)

        topPx =
            num ((sample.pos.y - tr.boundsMinY - span) * followCamScale)

        vb =
            num (sample.pos.x - span) ++ " " ++ num (sample.pos.y - span) ++ " " ++ num boxSize ++ " " ++ num boxSize
    in
    Svg.svg
        [ SAttr.width pxSize
        , SAttr.height pxSize
        , SAttr.viewBox vb
        , style "position" "absolute"
        , style "left" (leftPx ++ "px")
        , style "top" (topPx ++ "px")
        , style "display" "block"
        , style "pointer-events" "none"
        ]
        [ renderStartGantry tr gantryState ]


{-| Individual GPU-composited car sprite for FollowCam (80x80 CSS px over a 50x50
world viewBox = exact 1.6x scale matching Layer 1). Zero large-SVG repaints per frame.
-}
renderFollowCar : Vec2 -> Car -> Html msg
renderFollowCar camPos car =
    let
        deg =
            car.angle * 180.0 / pi

        sx =
            (car.pos.x - camPos.x) * followCamScale - 40.0

        sy =
            (car.pos.y - camPos.y) * followCamScale - 40.0

        wheelDegInt =
            round (car.steerAngle * 60.0 / pi) * 3
    in
    div
        [ style "position" "absolute"
        , style "left" "0"
        , style "top" "0"
        , style "width" "80px"
        , style "height" "80px"
        , style "will-change" "transform"
        , style "transform" ("translate3d(" ++ num2 sx ++ "px," ++ num2 sy ++ "px,0)")
        ]
        [ div
            [ style "width" "80px"
            , style "height" "80px"
            , style "transform" ("rotate(" ++ num2 deg ++ "deg)")
            ]
            [ Lazy.lazy6 renderCarSpriteSvg car.vehicleId car.color car.accentColor wheelDegInt car.braking car.throttling ]
        , if car.driver == Human then
            div
                [ style "position" "absolute"
                , style "left" "34px"
                , style "top" "2px"
                , style "width" "0"
                , style "height" "0"
                , style "border-left" "6px solid transparent"
                , style "border-right" "6px solid transparent"
                , style "border-top" "9px solid #fde047"
                ]
                []

          else
            text ""
        ]


renderCarSpriteSvg : VehicleId -> String -> String -> Int -> Bool -> Bool -> Html msg
renderCarSpriteSvg vid color accent wheelDegInt braking throttling =
    Svg.svg
        [ SAttr.width "80"
        , SAttr.height "80"
        , SAttr.viewBox "-25 -25 50 50"
        , style "display" "block"
        ]
        [ Lazy.lazy2 renderCarFrontWheels vid wheelDegInt
        , Lazy.lazy3 renderCarChassis vid color accent
        , Lazy.lazy3 renderCarEffects vid braking throttling
        ]


renderStaticTrack : Track -> Svg msg
renderStaticTrack tr =
    let
        centerPath =
            trackCenterlinePath tr

        gridSlots =
            Track.startingGrid tr 6
    in
    Svg.g []
        [ -- Organic retro grass textures (no artificial stripes)
          Svg.defs []
            [ Svg.pattern
                [ SAttr.id "outfieldGrass"
                , SAttr.width "120"
                , SAttr.height "120"
                , Attr.attribute "patternUnits" "userSpaceOnUse"
                ]
                [ Svg.rect [ SAttr.x "0", SAttr.y "0", SAttr.width "120", SAttr.height "120", SAttr.fill "#224620" ] []

                -- Soft mottled meadow patches
                , Svg.ellipse [ SAttr.cx "26", SAttr.cy "28", SAttr.rx "24", SAttr.ry "18", SAttr.fill "#274f24", SAttr.opacity "0.65" ] []
                , Svg.ellipse [ SAttr.cx "88", SAttr.cy "34", SAttr.rx "20", SAttr.ry "16", SAttr.fill "#1d3d1b", SAttr.opacity "0.55" ] []
                , Svg.ellipse [ SAttr.cx "62", SAttr.cy "86", SAttr.rx "28", SAttr.ry "20", SAttr.fill "#295226", SAttr.opacity "0.55" ] []
                , Svg.ellipse [ SAttr.cx "14", SAttr.cy "96", SAttr.rx "18", SAttr.ry "14", SAttr.fill "#1d3d1b", SAttr.opacity "0.5" ] []

                -- Subtle retro grass tufts
                , Svg.path
                    [ SAttr.d "M 18 22 l -1.6 -4 m 1.6 4 l 1.8 -3.5 M 54 18 l -1.6 -3.5 m 1.6 3.5 l 1.6 -4 M 96 42 l -1.8 -4 m 1.8 4 l 1.5 -3.5 M 34 64 l -1.5 -3.5 m 1.5 3.5 l 1.8 -4 M 78 78 l -1.8 -4 m 1.8 4 l 1.5 -3.5 M 108 102 l -1.5 -3.5 m 1.5 3.5 l 1.8 -4 M 24 106 l -1.8 -4 m 1.8 4 l 1.5 -3.5 M 64 48 l -1.5 -3.5 m 1.5 3.5 l 1.6 -3.5"
                    , SAttr.stroke "#356630"
                    , SAttr.strokeWidth "1.1"
                    , SAttr.strokeLinecap "round"
                    , SAttr.opacity "0.38"
                    ]
                    []
                , Svg.path
                    [ SAttr.d "M 42 36 l -1.6 -3.5 m 1.6 3.5 l 1.6 -3.5 M 84 14 l -1.6 -3.5 m 1.6 3.5 l 1.6 -3.5 M 12 72 l -1.6 -3.5 m 1.6 3.5 l 1.6 -3.5 M 92 92 l -1.6 -3.5 m 1.6 3.5 l 1.6 -3.5"
                    , SAttr.stroke "#183416"
                    , SAttr.strokeWidth "1.0"
                    , SAttr.strokeLinecap "round"
                    , SAttr.opacity "0.38"
                    ]
                    []
                ]
            , Svg.pattern
                [ SAttr.id "vergeGrass"
                , SAttr.width "96"
                , SAttr.height "96"
                , Attr.attribute "patternUnits" "userSpaceOnUse"
                ]
                [ Svg.rect [ SAttr.x "0", SAttr.y "0", SAttr.width "96", SAttr.height "96", SAttr.fill "#2f5f29" ] []
                , Svg.ellipse [ SAttr.cx "24", SAttr.cy "24", SAttr.rx "20", SAttr.ry "15", SAttr.fill "#366b2e", SAttr.opacity "0.52" ] []
                , Svg.ellipse [ SAttr.cx "72", SAttr.cy "66", SAttr.rx "22", SAttr.ry "16", SAttr.fill "#2a5624", SAttr.opacity "0.48" ] []
                , Svg.ellipse [ SAttr.cx "74", SAttr.cy "22", SAttr.rx "16", SAttr.ry "12", SAttr.fill "#386f30", SAttr.opacity "0.36" ] []
                , Svg.path
                    [ SAttr.d "M 14 18 l -1.4 -3 m 1.4 3 l 1.4 -3 M 48 28 l -1.4 -3 m 1.4 3 l 1.4 -3 M 82 40 l -1.4 -3 m 1.4 3 l 1.4 -3 M 28 62 l -1.4 -3 m 1.4 3 l 1.4 -3 M 64 78 l -1.4 -3 m 1.4 3 l 1.4 -3 M 16 84 l -1.4 -3 m 1.4 3 l 1.4 -3 M 86 86 l -1.4 -3 m 1.4 3 l 1.4 -3"
                    , SAttr.stroke "#437f39"
                    , SAttr.strokeWidth "1.0"
                    , SAttr.strokeLinecap "round"
                    , SAttr.opacity "0.38"
                    ]
                    []
                , Svg.path
                    [ SAttr.d "M 36 12 l -1.3 -2.6 m 1.3 2.6 l 1.3 -2.6 M 62 48 l -1.3 -2.6 m 1.3 2.6 l 1.3 -2.6 M 44 82 l -1.3 -2.6 m 1.3 2.6 l 1.3 -2.6"
                    , SAttr.stroke "#234a1e"
                    , SAttr.strokeWidth "0.95"
                    , SAttr.strokeLinecap "round"
                    , SAttr.opacity "0.36"
                    ]
                    []
                ]
            ]

        -- 1. Outfield natural meadow grass backdrop
        , Svg.rect
            [ SAttr.x (num (tr.boundsMinX - 420))
            , SAttr.y (num (tr.boundsMinY - 420))
            , SAttr.width (num (tr.boundsMaxX - tr.boundsMinX + 840))
            , SAttr.height (num (tr.boundsMaxY - tr.boundsMinY + 840))
            , SAttr.fill "url(#outfieldGrass)"
            ]
            []

        -- 2. Motorsport Armco Steel Guardrails & Concrete Barrier Apron (exact barrierDist edge!)
        -- Soft ground shadow under barrier assembly
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#0b1a0a"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0 + 28.0))
            , SAttr.strokeLinejoin "round"
            , SAttr.opacity "0.42"
            ]
            []

        -- Outer concrete barrier pad
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#475569"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0 + 20.0))
            , SAttr.strokeLinejoin "round"
            ]
            []

        -- Metallic Armco guardrail body
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#94a3b8"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0 + 13.0))
            , SAttr.strokeLinejoin "round"
            ]
            []

        -- Specular steel top ridge + guardrail fence posts
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#e2e8f0"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0 + 9.0))
            , SAttr.strokeLinejoin "round"
            ]
            []
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#334155"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0 + 15.0))
            , SAttr.strokeLinejoin "round"
            , SAttr.strokeDasharray "2.5 14.5"
            ]
            []

        -- Dark inner barrier lip right along physical boundary
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#1e293b"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0 + 4.0))
            , SAttr.strokeLinejoin "round"
            ]
            []

        -- 3. Natural Circuit Turf Verge (inside barrier corridor)
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "url(#vergeGrass)"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0))
            , SAttr.strokeLinejoin "round"
            ]
            []

        -- Subtle dark grass wear/shadow right along inner base of barrier walls
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#1e3f1a"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0 - 2.0))
            , SAttr.strokeLinejoin "round"
            , SAttr.opacity "0.22"
            ]
            []
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "url(#vergeGrass)"
            , SAttr.strokeWidth (num (tr.barrierDist * 2.0 - 12.0))
            , SAttr.strokeLinejoin "round"
            ]
            []

        -- 4. Corner Tire-Wall Stacks along high-speed outer walls
        , renderTireWalls tr.tireWalls

        -- 5. Seamless Sand / Gravel Traps (layered border -> fill -> raked ridges)
        , renderSandTraps tr.sandTraps

        -- Subtle dirt/soil shoulder edging where tarmac meets grass
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#4b4536"
            , SAttr.strokeWidth (num (tr.roadHalfWidth * 2.0 + 8.0))
            , SAttr.strokeLinejoin "round"
            , SAttr.opacity "0.6"
            ]
            []

        -- 6. Layered Asphalt Base + Precision Equal-Length Corner Kerbs
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#1e242d"
            , SAttr.strokeWidth (num (tr.roadHalfWidth * 2.0 + 2.0))
            , SAttr.strokeLinejoin "round"
            ]
            []

        -- Equal-length non-overlapping red/white polygon kerbs hugging both edges of corners
        , renderCornerKerbs tr

        -- Crisp white painted track limits + main tarmac + rubbered groove
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#e2e8f0"
            , SAttr.strokeWidth (num (tr.roadHalfWidth * 2.0 - 2.0))
            , SAttr.strokeLinejoin "round"
            , SAttr.opacity "0.88"
            ]
            []
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#303744"
            , SAttr.strokeWidth (num (tr.roadHalfWidth * 2.0 - 7.5))
            , SAttr.strokeLinejoin "round"
            ]
            []
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#252b36"
            , SAttr.strokeWidth (num (tr.roadHalfWidth * 2.0 - 26.0))
            , SAttr.strokeLinejoin "round"
            ]
            []
        , Svg.path
            [ SAttr.d centerPath
            , SAttr.fill "none"
            , SAttr.stroke "#64748b"
            , SAttr.strokeWidth "2"
            , SAttr.strokeDasharray "14 22"
            , SAttr.strokeLinejoin "round"
            , SAttr.opacity "0.42"
            ]
            []

        -- 8. Painted Starting Grid Boxes & Checkered Start/Finish Line
        , Svg.g [] (List.map renderGridBox gridSlots)
        , renderStartFinish tr

        -- 9. Trackside Grandstand, Pit Complex & Retro Trees
        , renderGrandstand tr.grandstand
        , renderPitBuilding tr.pitBuilding
        , Svg.g [] (List.map renderTree tr.decorTrees)
        ]


renderTireWalls : List { pos : Vec2, isRed : Bool } -> Svg msg
renderTireWalls tires =
    Svg.g []
        (List.map
            (\t ->
                let
                    wrapColor =
                        if t.isRed then
                            "#dc2626"

                        else
                            "#f1f5f9"
                in
                Svg.g [ SAttr.transform ("translate(" ++ num t.pos.x ++ "," ++ num t.pos.y ++ ")") ]
                    [ Svg.circle [ SAttr.cx "1.2", SAttr.cy "1.5", SAttr.r "6.4", SAttr.fill "#091309", SAttr.opacity "0.48" ] []
                    , Svg.circle [ SAttr.cx "0", SAttr.cy "0", SAttr.r "6.0", SAttr.fill "#0f172a" ] []
                    , Svg.circle [ SAttr.cx "0", SAttr.cy "0", SAttr.r "4.7", SAttr.fill wrapColor ] []
                    , Svg.circle [ SAttr.cx "0", SAttr.cy "0", SAttr.r "2.3", SAttr.fill "#1e293b" ] []
                    ]
            )
            tires
        )


{-| Render smooth, continuous, equal-length red/white kerb blocks hugging the inner
and outer asphalt edges of every corner. Consecutive `hasCurb` segments are merged
into contiguous runs and divided into an odd integer count of equal-length quads
so no block overlaps another and no end block is ever trimmed short.
-}
renderCornerKerbs : Track -> Svg msg
renderCornerKerbs tr =
    let
        runs =
            collectCurbRuns tr.segments

        kerbPolysForRun run =
            renderKerbSide tr 1.0 run ++ renderKerbSide tr -1.0 run
    in
    Svg.g [] (List.concatMap kerbPolysForRun runs)


collectCurbRuns : List TrackSegment -> List (List TrackSegment)
collectCurbRuns segs =
    let
        step seg ( currentRun, finishedRuns ) =
            if seg.hasCurb then
                ( seg :: currentRun, finishedRuns )

            else if List.isEmpty currentRun then
                ( [], finishedRuns )

            else
                ( [], List.reverse currentRun :: finishedRuns )

        ( tailRun, built ) =
            List.foldl step ( [], [] ) segs

        rawRuns =
            if List.isEmpty tailRun then
                List.reverse built

            else
                List.reverse (List.reverse tailRun :: built)
    in
    -- Merge wrap-around run if both segment 0 and the last segment have curbs
    case ( List.head segs, List.head (List.reverse segs) ) of
        ( Just firstSeg, Just lastSeg ) ->
            if firstSeg.hasCurb && lastSeg.hasCurb && List.length rawRuns >= 2 then
                case ( rawRuns, List.reverse rawRuns ) of
                    ( firstRun :: restRuns, lastRun :: _ ) ->
                        let
                            middle =
                                List.take (List.length restRuns - 1) restRuns
                        in
                        (lastRun ++ firstRun) :: middle

                    _ ->
                        rawRuns

            else
                rawRuns

        _ ->
            rawRuns


renderKerbSide : Track -> Float -> List TrackSegment -> List (Svg msg)
renderKerbSide tr side run =
    let
        -- Build smooth vertex list with averaged unit normals so adjacent quads share exact seams
        normPair nx ny =
            let
                m =
                    sqrt (nx * nx + ny * ny)
            in
            if m > 0.0001 then
                ( nx / m, ny / m )

            else
                ( 1.0, 0.0 )

        buildVerts segs =
            case segs of
                [] ->
                    []

                first :: rest ->
                    let
                        startVert =
                            { pos = first.p0, nx = first.nx, ny = first.ny }

                        go prev remaining acc =
                            case remaining of
                                [] ->
                                    List.reverse ({ pos = prev.p1, nx = prev.nx, ny = prev.ny } :: acc)

                                cur :: tail ->
                                    let
                                        ( anx, any ) =
                                            normPair (prev.nx + cur.nx) (prev.ny + cur.ny)
                                    in
                                    go cur tail ({ pos = cur.p0, nx = anx, ny = any } :: acc)
                    in
                    go first rest [ startVert ]

        verts =
            buildVerts run

        inOff =
            side * (tr.roadHalfWidth - 0.8)

        outOff =
            side * (tr.roadHalfWidth + tr.curbWidth)

        offsetVert v =
            { inn = { x = v.pos.x + v.nx * inOff, y = v.pos.y + v.ny * inOff }
            , out = { x = v.pos.x + v.nx * outOff, y = v.pos.y + v.ny * outOff }
            , mid =
                { x = v.pos.x + v.nx * ((inOff + outOff) * 0.5)
                , y = v.pos.y + v.ny * ((inOff + outOff) * 0.5)
                }
            }

        railPts =
            List.map offsetVert verts

        -- Build cumulative arc-length segments along the mid-rail
        buildRailSegs pts =
            case pts of
                a :: b :: rest ->
                    let
                        dx =
                            b.mid.x - a.mid.x

                        dy =
                            b.mid.y - a.mid.y

                        len =
                            max 0.001 (sqrt (dx * dx + dy * dy))
                    in
                    { a = a, b = b, len = len } :: buildRailSegs (b :: rest)

                _ ->
                    []

        railSegs =
            buildRailSegs railPts

        totalLen =
            List.foldl (\s acc -> acc + s.len) 0.0 railSegs

        -- Always pick an odd count >= 3 so strip starts & ends with full-length matching red blocks
        rawCount =
            max 3 (round (totalLen / 14.0))

        blockCount =
            if modBy 2 rawCount == 0 then
                rawCount + 1

            else
                rawCount

        blockLen =
            totalLen / toFloat blockCount

        sampleAt dist segs =
            case segs of
                [] ->
                    { inn = { x = 0, y = 0 }, out = { x = 0, y = 0 } }

                s :: rest ->
                    if dist <= s.len || List.isEmpty rest then
                        let
                            t =
                                clamp 0.0 1.0 (dist / s.len)
                        in
                        { inn =
                            { x = s.a.inn.x + (s.b.inn.x - s.a.inn.x) * t
                            , y = s.a.inn.y + (s.b.inn.y - s.a.inn.y) * t
                            }
                        , out =
                            { x = s.a.out.x + (s.b.out.x - s.a.out.x) * t
                            , y = s.a.out.y + (s.b.out.y - s.a.out.y) * t
                            }
                        }

                    else
                        sampleAt (dist - s.len) rest

        makeBlock idx =
            let
                pA =
                    sampleAt (toFloat idx * blockLen) railSegs

                pB =
                    sampleAt (toFloat (idx + 1) * blockLen) railSegs

                ptsStr =
                    num2 pA.inn.x
                        ++ ","
                        ++ num2 pA.inn.y
                        ++ " "
                        ++ num2 pA.out.x
                        ++ ","
                        ++ num2 pA.out.y
                        ++ " "
                        ++ num2 pB.out.x
                        ++ ","
                        ++ num2 pB.out.y
                        ++ " "
                        ++ num2 pB.inn.x
                        ++ ","
                        ++ num2 pB.inn.y

                fillCol =
                    if modBy 2 idx == 0 then
                        "#dc2626"

                    else
                        "#f8fafc"
            in
            Svg.polygon
                [ SAttr.points ptsStr
                , SAttr.fill fillCol
                , SAttr.stroke "#1e293b"
                , SAttr.strokeWidth "0.85"
                , SAttr.strokeLinejoin "miter"
                ]
                []
    in
    if totalLen < 8.0 then
        []

    else
        List.range 0 (blockCount - 1)
            |> List.map makeBlock


renderSandTraps : List SandTrap -> Svg msg
renderSandTraps traps =
    let
        strokeLayer color extraWidth dash =
            Svg.g []
                (List.map
                    (\trap ->
                        Svg.line
                            ([ SAttr.x1 (num trap.x1)
                             , SAttr.y1 (num trap.y1)
                             , SAttr.x2 (num trap.x2)
                             , SAttr.y2 (num trap.y2)
                             , SAttr.stroke color
                             , SAttr.strokeWidth (num (trap.radius * 2.0 + extraWidth))
                             , SAttr.strokeLinecap "round"
                             ]
                                ++ dash
                            )
                            []
                    )
                    traps
                )
    in
    Svg.g []
        [ strokeLayer "#c29b5b" 4.0 []
        , strokeLayer "#dec084" -4.0 []
        , strokeLayer "#cfb073" -18.0 [ SAttr.strokeDasharray "4 10" ]
        ]


renderStartFinish : Track -> Svg msg
renderStartFinish tr =
    let
        sample =
            Track.pointAtDist tr 0.0

        angleDeg =
            atan2 sample.tangent.y sample.tangent.x * 180.0 / pi

        halfW =
            tr.roadHalfWidth - 2.0

        squares =
            8

        sqSize =
            (halfW * 2.0) / toFloat squares

        checker row col =
            let
                isWhite =
                    modBy 2 (row + col) == 0
            in
            Svg.rect
                [ SAttr.x (num (toFloat col * 7.0 - 7.0))
                , SAttr.y (num (-halfW + toFloat row * sqSize))
                , SAttr.width "7"
                , SAttr.height (num sqSize)
                , SAttr.fill
                    (if isWhite then
                        "#f8fafc"

                     else
                        "#0f172a"
                    )
                ]
                []

        allCheckers =
            List.range 0 (squares - 1)
                |> List.concatMap (\r -> [ checker r 0, checker r 1 ])
    in
    Svg.g
        [ SAttr.transform ("translate(" ++ num sample.pos.x ++ "," ++ num sample.pos.y ++ ") rotate(" ++ num angleDeg ++ ")") ]
        allCheckers


renderGridBox : { pos : Vec2, angle : Float, trackDist : Float } -> Svg msg
renderGridBox slot =
    let
        deg =
            slot.angle * 180.0 / pi
    in
    Svg.g [ SAttr.transform ("translate(" ++ num slot.pos.x ++ "," ++ num slot.pos.y ++ ") rotate(" ++ num deg ++ ")") ]
        [ Svg.polyline
            [ SAttr.points "12,-11 19,-11 19,11 12,11"
            , SAttr.fill "none"
            , SAttr.stroke "#e2e8f0"
            , SAttr.strokeWidth "2"
            , SAttr.opacity "0.65"
            ]
            []
        ]


renderStartGantry : Track -> Int -> Svg msg
renderStartGantry tr gantryState =
    let
        sample =
            Track.pointAtDist tr 0.0

        angleDeg =
            atan2 sample.tangent.y sample.tangent.x * 180.0 / pi

        span =
            tr.roadHalfWidth + 16.0

        lightColor idx =
            if gantryState == 4 then
                "#22c55e"

            else if gantryState == 5 then
                "#fde047"

            else if idx <= gantryState then
                "#ef4444"

            else
                "#334155"
    in
    Svg.g
        [ SAttr.transform ("translate(" ++ num sample.pos.x ++ "," ++ num sample.pos.y ++ ") rotate(" ++ num angleDeg ++ ")") ]
        [ -- Cast shadow on tarmac
          Svg.rect [ SAttr.x "4", SAttr.y (num -span), SAttr.width "12", SAttr.height (num (span * 2.0)), SAttr.fill "#000000", SAttr.opacity "0.24" ] []

        -- Gantry bridge beam
        , Svg.rect [ SAttr.x "-6", SAttr.y (num -span), SAttr.width "12", SAttr.height (num (span * 2.0)), SAttr.rx "2", SAttr.fill "#1e293b", SAttr.stroke "#64748b", SAttr.strokeWidth "1.2" ] []
        , Svg.rect [ SAttr.x "-3", SAttr.y (num -(span - 10)), SAttr.width "6", SAttr.height (num ((span - 10) * 2.0)), SAttr.fill "#334155" ] []

        -- Support towers
        , Svg.rect [ SAttr.x "-8", SAttr.y (num -(span + 7)), SAttr.width "16", SAttr.height "11", SAttr.rx "2", SAttr.fill "#475569", SAttr.stroke "#0f172a", SAttr.strokeWidth "1.2" ] []
        , Svg.rect [ SAttr.x "-8", SAttr.y (num (span - 4)), SAttr.width "16", SAttr.height "11", SAttr.rx "2", SAttr.fill "#475569", SAttr.stroke "#0f172a", SAttr.strokeWidth "1.2" ] []

        -- Central start light pods
        , Svg.rect [ SAttr.x "-5", SAttr.y "-22", SAttr.width "10", SAttr.height "44", SAttr.rx "2", SAttr.fill "#0f172a", SAttr.stroke "#94a3b8", SAttr.strokeWidth "0.9" ] []
        , Svg.circle [ SAttr.cx "0", SAttr.cy "-13", SAttr.r "3.2", SAttr.fill (lightColor 1) ] []
        , Svg.circle [ SAttr.cx "0", SAttr.cy "0", SAttr.r "3.2", SAttr.fill (lightColor 2) ] []
        , Svg.circle [ SAttr.cx "0", SAttr.cy "13", SAttr.r "3.2", SAttr.fill (lightColor 3) ] []
        ]


renderGrandstand : { pos : Vec2, angle : Float, width : Float } -> Svg msg
renderGrandstand gs =
    let
        deg =
            gs.angle * 180.0 / pi

        hw =
            gs.width * 0.5

        spectatorRow yOff cols =
            cols
                |> List.indexedMap
                    (\i col ->
                        Svg.rect
                            [ SAttr.x (num (-hw + 14.0 + toFloat i * 16.0))
                            , SAttr.y (num yOff)
                            , SAttr.width "10"
                            , SAttr.height "5"
                            , SAttr.rx "1.5"
                            , SAttr.fill col
                            ]
                            []
                    )

        crowd1 =
            [ "#ef4444", "#38bdf8", "#fde047", "#f8fafc", "#22c55e", "#f97316", "#a855f7", "#ef4444", "#38bdf8", "#fde047" ]

        crowd2 =
            [ "#f8fafc", "#f97316", "#22c55e", "#ef4444", "#38bdf8", "#fde047", "#ec4899", "#f8fafc", "#22c55e", "#f97316" ]
    in
    Svg.g
        [ SAttr.transform ("translate(" ++ num gs.pos.x ++ "," ++ num gs.pos.y ++ ") rotate(" ++ num deg ++ ")") ]
        ([ -- Shadow
           Svg.rect [ SAttr.x (num (-hw + 5)), SAttr.y "-18", SAttr.width (num gs.width), SAttr.height "44", SAttr.rx "4", SAttr.fill "#000000", SAttr.opacity "0.35" ] []

         -- Concrete base & stepped seating tiers
         , Svg.rect [ SAttr.x (num -hw), SAttr.y "-22", SAttr.width (num gs.width), SAttr.height "44", SAttr.rx "4", SAttr.fill "#334155", SAttr.stroke "#0f172a", SAttr.strokeWidth "1.8" ] []
         , Svg.rect [ SAttr.x (num (-hw + 5)), SAttr.y "-17", SAttr.width (num (gs.width - 10)), SAttr.height "10", SAttr.fill "#475569" ] []
         , Svg.rect [ SAttr.x (num (-hw + 5)), SAttr.y "-5", SAttr.width (num (gs.width - 10)), SAttr.height "10", SAttr.fill "#64748b" ] []
         , Svg.rect [ SAttr.x (num (-hw + 5)), SAttr.y "7", SAttr.width (num (gs.width - 10)), SAttr.height "10", SAttr.fill "#475569" ] []
         ]
            ++ spectatorRow -14.5 crowd1
            ++ spectatorRow -2.5 crowd2
            ++ spectatorRow 9.5 (List.reverse crowd1)
            ++ [ -- Partial retro awning canopy along back edge
                 Svg.rect [ SAttr.x (num (-hw + 2)), SAttr.y "-22", SAttr.width (num (gs.width - 4)), SAttr.height "8", SAttr.rx "2", SAttr.fill "#dc2626", SAttr.opacity "0.9" ] []
               , Svg.line [ SAttr.x1 (num (-hw + 4)), SAttr.y1 "-18", SAttr.x2 (num (hw - 4)), SAttr.y2 "-18", SAttr.stroke "#f8fafc", SAttr.strokeWidth "2", SAttr.strokeDasharray "14 14" ] []
               ]
        )


renderPitBuilding : { pos : Vec2, angle : Float, width : Float } -> Svg msg
renderPitBuilding pit =
    let
        deg =
            pit.angle * 180.0 / pi

        hw =
            pit.width * 0.5
    in
    Svg.g
        [ SAttr.transform ("translate(" ++ num pit.pos.x ++ "," ++ num pit.pos.y ++ ") rotate(" ++ num deg ++ ")") ]
        [ -- Shadow
          Svg.rect [ SAttr.x (num (-hw + 4)), SAttr.y "-13", SAttr.width (num pit.width), SAttr.height "32", SAttr.rx "3", SAttr.fill "#000000", SAttr.opacity "0.32" ] []

        -- Garage roof
        , Svg.rect [ SAttr.x (num -hw), SAttr.y "-16", SAttr.width (num pit.width), SAttr.height "32", SAttr.rx "3", SAttr.fill "#475569", SAttr.stroke "#0f172a", SAttr.strokeWidth "1.8" ] []
        , Svg.rect [ SAttr.x (num (-hw + 4)), SAttr.y "-12", SAttr.width (num (pit.width - 8)), SAttr.height "24", SAttr.rx "2", SAttr.fill "#64748b" ] []

        -- Roof skylight & AC units
        , Svg.rect [ SAttr.x (num (-hw + 14)), SAttr.y "-7", SAttr.width "26", SAttr.height "14", SAttr.rx "1.5", SAttr.fill "#334155", SAttr.stroke "#94a3b8", SAttr.strokeWidth "0.8" ] []
        , Svg.rect [ SAttr.x "-14", SAttr.y "-7", SAttr.width "28", SAttr.height "14", SAttr.rx "1.5", SAttr.fill "#334155", SAttr.stroke "#94a3b8", SAttr.strokeWidth "0.8" ] []
        , Svg.rect [ SAttr.x (num (hw - 40)), SAttr.y "-7", SAttr.width "26", SAttr.height "14", SAttr.rx "1.5", SAttr.fill "#334155", SAttr.stroke "#94a3b8", SAttr.strokeWidth "0.8" ] []

        -- Racing accent trim along roof edge
        , Svg.rect [ SAttr.x (num -hw), SAttr.y "11", SAttr.width (num pit.width), SAttr.height "4", SAttr.fill "#0284c7" ] []
        ]


renderTree : { pos : Vec2, size : Float, kind : Int } -> Svg msg
renderTree tree =
    let
        r =
            tree.size
    in
    Svg.g [ SAttr.transform ("translate(" ++ num tree.pos.x ++ "," ++ num tree.pos.y ++ ")") ]
        (if tree.kind == 0 then
            -- Lush oak canopy
            [ Svg.circle [ SAttr.cx "4", SAttr.cy "6", SAttr.r (num (r * 1.02)), SAttr.fill "#0c1c0b", SAttr.opacity "0.45" ] []
            , Svg.circle [ SAttr.cx "0", SAttr.cy "0", SAttr.r (num r), SAttr.fill "#1a4720" ] []
            , Svg.circle [ SAttr.cx (num (-r * 0.28)), SAttr.cy (num (-r * 0.18)), SAttr.r (num (r * 0.72)), SAttr.fill "#26632d" ] []
            , Svg.circle [ SAttr.cx (num (r * 0.25)), SAttr.cy (num (r * 0.22)), SAttr.r (num (r * 0.58)), SAttr.fill "#1f5425" ] []
            , Svg.circle [ SAttr.cx (num (-r * 0.34)), SAttr.cy (num (-r * 0.32)), SAttr.r (num (r * 0.34)), SAttr.fill "#3e8b44" ] []
            ]

         else
            -- Layered dark pine tree
            [ Svg.circle [ SAttr.cx "4", SAttr.cy "5", SAttr.r (num (r * 0.96)), SAttr.fill "#0c1c0b", SAttr.opacity "0.45" ] []
            , Svg.circle [ SAttr.cx "0", SAttr.cy "0", SAttr.r (num r), SAttr.fill "#143822" ] []
            , Svg.circle [ SAttr.cx (num (-r * 0.1)), SAttr.cy (num (-r * 0.1)), SAttr.r (num (r * 0.68)), SAttr.fill "#1d5232" ] []
            , Svg.circle [ SAttr.cx (num (-r * 0.18)), SAttr.cy (num (-r * 0.18)), SAttr.r (num (r * 0.36)), SAttr.fill "#2c7347" ] []
            ]
        )


{-| Batch all tire skidmarks into just 3 SVG `<path>` elements (by surface color)
so even 130 skid segments cost only 3 DOM nodes instead of hundreds.
-}
renderSkidMarksBatched : List SkidMark -> Svg msg
renderSkidMarksBatched skids =
    if List.isEmpty skids then
        Svg.g [] []

    else
        let
            appendSeg s acc =
                ("M" ++ num s.x1 ++ " " ++ num s.y1 ++ "L" ++ num s.x2 ++ " " ++ num s.y2) :: acc

            splitByColor s ( dark, grass, sand ) =
                if s.color == "#a8834b" then
                    ( dark, grass, appendSeg s sand )

                else if s.color == "#2c4c22" then
                    ( dark, appendSeg s grass, sand )

                else
                    ( appendSeg s dark, grass, sand )

            ( darkSegs, grassSegs, sandSegs ) =
                List.foldl splitByColor ( [], [], [] ) skids

            pathFor color op segs =
                if List.isEmpty segs then
                    Svg.g [] []

                else
                    Svg.path
                        [ SAttr.d (String.join " " segs)
                        , SAttr.fill "none"
                        , SAttr.stroke color
                        , SAttr.strokeWidth "3.2"
                        , SAttr.strokeLinecap "round"
                        , SAttr.opacity op
                        ]
                        []
        in
        Svg.g []
            [ pathFor "#14161c" "0.42" darkSegs
            , pathFor "#25421c" "0.45" grassSegs
            , pathFor "#a67f45" "0.50" sandSegs
            ]


renderParticle : Particle -> Svg msg
renderParticle p =
    let
        alpha =
            clamp 0.0 0.9 (p.life / max 0.01 p.maxLife)
    in
    Svg.circle
        [ SAttr.cx (num p.x)
        , SAttr.cy (num p.y)
        , SAttr.r (num (p.radius * (0.6 + 0.6 * (1.0 - alpha))))
        , SAttr.fill p.color
        , SAttr.opacity (num alpha)
        ]
        []


renderCar : Car -> Svg msg
renderCar car =
    let
        deg =
            car.angle * 180.0 / pi

        wheelDegInt =
            round (car.steerAngle * 60.0 / pi) * 3
    in
    Svg.g []
        [ Svg.g
            [ SAttr.transform ("translate(" ++ num2 car.pos.x ++ "," ++ num2 car.pos.y ++ ") rotate(" ++ num2 deg ++ ")") ]
            [ -- Rotating front wheels (only 2 small nodes update when steering changes)
              Lazy.lazy2 renderCarFrontWheels car.vehicleId wheelDegInt

            -- 100% static detailed chassis + drop shadow (NEVER re-renders after race start!)
            , Lazy.lazy3 renderCarChassis car.vehicleId car.color car.accentColor

            -- Dynamic brake lights / exhaust flame (only updates on state toggle)
            , Lazy.lazy3 renderCarEffects car.vehicleId car.braking car.throttling
            , if car.impactFlash > 0.02 then
                Svg.ellipse
                    [ SAttr.cx "0"
                    , SAttr.cy "0"
                    , SAttr.rx (num (car.spec.length * 0.58))
                    , SAttr.ry (num (car.spec.width * 0.65))
                    , SAttr.fill "none"
                    , SAttr.stroke "#fde047"
                    , SAttr.strokeWidth "2"
                    , SAttr.opacity (num (clamp 0 1 (car.impactFlash * 4.5)))
                    ]
                    []

              else
                Svg.g [] []
            ]
        , if car.driver == Human then
            Svg.g [ SAttr.transform ("translate(" ++ num2 car.pos.x ++ "," ++ num2 (car.pos.y - 22.0) ++ ")") ]
                [ Svg.polygon
                    [ SAttr.points "0,6 -4,0 4,0"
                    , SAttr.fill "#fde047"
                    , SAttr.stroke "#0f172a"
                    , SAttr.strokeWidth "1"
                    ]
                    []
                ]

          else
            Svg.g [] []
        ]


renderWheel : Float -> Float -> Float -> Float -> Float -> String -> Svg msg
renderWheel x y w h rot hubColor =
    Svg.g [ SAttr.transform ("translate(" ++ num x ++ "," ++ num y ++ ") rotate(" ++ num rot ++ ")") ]
        [ Svg.rect
            [ SAttr.x (num (-w * 0.5))
            , SAttr.y (num (-h * 0.5))
            , SAttr.width (num w)
            , SAttr.height (num h)
            , SAttr.rx "1.3"
            , SAttr.fill "#090d16"
            , SAttr.stroke "#334155"
            , SAttr.strokeWidth "0.55"
            ]
            []
        , Svg.line
            [ SAttr.x1 (num (-w * 0.3))
            , SAttr.y1 "0"
            , SAttr.x2 (num (w * 0.3))
            , SAttr.y2 "0"
            , SAttr.stroke hubColor
            , SAttr.strokeWidth "0.8"
            , SAttr.opacity "0.7"
            ]
            []
        ]


renderCarFrontWheels : VehicleId -> Int -> Svg msg
renderCarFrontWheels vid rotInt =
    let
        rot =
            toFloat rotInt
    in
    case vid of
        Kart125 ->
            Svg.g []
                [ renderWheel 7.5 -6.8 5.6 3.2 rot "#cbd5e1"
                , renderWheel 7.5 6.8 5.6 3.2 rot "#cbd5e1"
                ]

        GtCoupe ->
            Svg.g []
                [ renderWheel 9.5 -7.8 6.4 2.8 rot "#94a3b8"
                , renderWheel 9.5 7.8 6.4 2.8 rot "#94a3b8"
                ]

        FormulaV8 ->
            Svg.g []
                [ renderWheel 10.0 -8.0 7.2 3.8 rot "#facc15"
                , renderWheel 10.0 8.0 7.2 3.8 rot "#facc15"
                ]


renderCarEffects : VehicleId -> Bool -> Bool -> Svg msg
renderCarEffects vid isBraking isThrottling =
    let
        brakeGlow x y1 y2 r =
            if isBraking then
                Svg.g []
                    [ Svg.circle [ SAttr.cx (num x), SAttr.cy (num y1), SAttr.r (num (r * 1.7)), SAttr.fill "#ef4444", SAttr.opacity "0.38" ] []
                    , Svg.circle [ SAttr.cx (num x), SAttr.cy (num y2), SAttr.r (num (r * 1.7)), SAttr.fill "#ef4444", SAttr.opacity "0.38" ] []
                    , Svg.circle [ SAttr.cx (num x), SAttr.cy (num y1), SAttr.r (num r), SAttr.fill "#ff3b3b" ] []
                    , Svg.circle [ SAttr.cx (num x), SAttr.cy (num y2), SAttr.r (num r), SAttr.fill "#ff3b3b" ] []
                    ]

            else
                Svg.g [] []

        exhaustFlame x y =
            if isThrottling then
                Svg.polygon
                    [ SAttr.points (num x ++ "," ++ num (y - 1.4) ++ " " ++ num (x - 4.8) ++ "," ++ num y ++ " " ++ num x ++ "," ++ num (y + 1.4))
                    , SAttr.fill "#fb923c"
                    , SAttr.opacity "0.85"
                    ]
                    []

            else
                Svg.g [] []
    in
    case vid of
        Kart125 ->
            Svg.g []
                [ exhaustFlame -10.8 3.8
                , brakeGlow -11.5 -3.0 3.0 1.9
                ]

        GtCoupe ->
            Svg.g []
                [ exhaustFlame -17.6 -3.5
                , exhaustFlame -17.6 3.5
                , brakeGlow -16.4 -5.0 5.0 2.3
                ]

        FormulaV8 ->
            Svg.g []
                [ exhaustFlame -16.8 0
                , brakeGlow -17.2 -0.6 0.6 2.1
                ]


{-| 100% static detailed retro top-down chassis silhouettes (cached permanently via Lazy.lazy3).
-}
renderCarChassis : VehicleId -> String -> String -> Svg msg
renderCarChassis vid primary accent =
    case vid of
        Kart125 ->
            Svg.g []
                [ -- Drop shadow
                  Svg.rect [ SAttr.x "-10.5", SAttr.y "-4.5", SAttr.width "25", SAttr.height "15", SAttr.rx "4", SAttr.fill "#000000", SAttr.opacity "0.34" ] []

                -- Rear & front steel axles
                , Svg.line [ SAttr.x1 "-8", SAttr.y1 "-7", SAttr.x2 "-8", SAttr.y2 "7", SAttr.stroke "#94a3b8", SAttr.strokeWidth "1.8" ] []
                , Svg.line [ SAttr.x1 "7.5", SAttr.y1 "-6.5", SAttr.x2 "7.5", SAttr.y2 "6.5", SAttr.stroke "#94a3b8", SAttr.strokeWidth "1.5" ] []

                -- Rear chunky kart slicks
                , renderWheel -8.0 -7.2 6.4 3.8 0 "#cbd5e1"
                , renderWheel -8.0 7.2 6.4 3.8 0 "#cbd5e1"

                -- Tubular steel chassis + rear bumper
                , Svg.rect [ SAttr.x "-11.5", SAttr.y "-5.2", SAttr.width "2.2", SAttr.height "10.4", SAttr.rx "1", SAttr.fill "#334155" ] []
                , Svg.rect [ SAttr.x "-9.5", SAttr.y "-3.6", SAttr.width "18.5", SAttr.height "7.2", SAttr.rx "2", SAttr.fill "#1e293b", SAttr.stroke "#64748b", SAttr.strokeWidth "0.8" ] []

                -- Sculpted sidepods with glossy stripe
                , Svg.rect [ SAttr.x "-5.2", SAttr.y "-6.2", SAttr.width "11.0", SAttr.height "3.2", SAttr.rx "1.4", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.8" ] []
                , Svg.rect [ SAttr.x "-5.2", SAttr.y "3.0", SAttr.width "11.0", SAttr.height "3.2", SAttr.rx "1.4", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.8" ] []
                , Svg.line [ SAttr.x1 "-4", SAttr.y1 "-4.6", SAttr.x2 "4.5", SAttr.y2 "-4.6", SAttr.stroke accent, SAttr.strokeWidth "1" ] []
                , Svg.line [ SAttr.x1 "-4", SAttr.y1 "4.6", SAttr.x2 "4.5", SAttr.y2 "4.6", SAttr.stroke accent, SAttr.strokeWidth "1" ] []

                -- Tapered nose fairing + white number badge
                , Svg.polygon [ SAttr.points "5.5,-5.2 12.8,-3.0 12.8,3.0 5.5,5.2", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.9" ] []
                , Svg.polygon [ SAttr.points "7.2,-2.6 11.4,-1.8 11.4,1.8 7.2,2.6", SAttr.fill accent ] []

                -- Side-mounted 2-stroke engine + chrome exhaust pipe
                , Svg.rect [ SAttr.x "-9.5", SAttr.y "2.0", SAttr.width "5.2", SAttr.height "3.4", SAttr.rx "0.8", SAttr.fill "#64748b", SAttr.stroke "#0f172a", SAttr.strokeWidth "0.6" ] []
                , Svg.line [ SAttr.x1 "-10.5", SAttr.y1 "3.8", SAttr.x2 "-5.5", SAttr.y2 "4.5", SAttr.stroke "#cbd5e1", SAttr.strokeWidth "1.4", SAttr.strokeLinecap "round" ] []

                -- Steering wheel + driver shoulders + glossy racing helmet
                , Svg.line [ SAttr.x1 "4.4", SAttr.y1 "-2.4", SAttr.x2 "4.4", SAttr.y2 "2.4", SAttr.stroke "#0f172a", SAttr.strokeWidth "1.5" ] []
                , Svg.ellipse [ SAttr.cx "-1.8", SAttr.cy "0", SAttr.rx "3.6", SAttr.ry "4.3", SAttr.fill "#1e293b", SAttr.stroke accent, SAttr.strokeWidth "0.7" ] []
                , Svg.circle [ SAttr.cx "-0.5", SAttr.cy "0", SAttr.r "3.5", SAttr.fill "#f8fafc", SAttr.stroke "#0f172a", SAttr.strokeWidth "0.9" ] []
                , Svg.path [ SAttr.d "M 0.8 -2.3 A 2.6 2.6 0 0 1 0.8 2.3 L 2.2 1.6 A 2.1 2.1 0 0 0 2.2 -1.6 Z", SAttr.fill "#0f172a" ] []
                , Svg.circle [ SAttr.cx "-1.7", SAttr.cy "-1.2", SAttr.r "1.0", SAttr.fill "#ffffff", SAttr.opacity "0.7" ] []
                ]

        GtCoupe ->
            Svg.g []
                [ -- Drop shadow
                  Svg.rect [ SAttr.x "-14.5", SAttr.y "-5.5", SAttr.width "33", SAttr.height "17", SAttr.rx "4.5", SAttr.fill "#000000", SAttr.opacity "0.35" ] []

                -- Subtle warm headlight beam cones
                , Svg.polygon [ SAttr.points "16.5,-6.2 28.5,-9.5 28.5,-2.5 16.5,-3.6", SAttr.fill "#fef08a", SAttr.opacity "0.14" ] []
                , Svg.polygon [ SAttr.points "16.5,3.6 28.5,2.5 28.5,9.5 16.5,6.2", SAttr.fill "#fef08a", SAttr.opacity "0.14" ] []

                -- Rear tires
                , renderWheel -9.5 -7.8 6.6 2.8 0 "#94a3b8"
                , renderWheel -9.5 7.8 6.6 2.8 0 "#94a3b8"

                -- Dual rear exhaust tips
                , Svg.rect [ SAttr.x "-17.6", SAttr.y "-4.5", SAttr.width "2.2", SAttr.height "2.0", SAttr.fill "#94a3b8" ] []
                , Svg.rect [ SAttr.x "-17.6", SAttr.y "2.5", SAttr.width "2.2", SAttr.height "2.0", SAttr.fill "#94a3b8" ] []

                -- Front carbon splitter
                , Svg.rect [ SAttr.x "14.5", SAttr.y "-7.6", SAttr.width "2.6", SAttr.height "15.2", SAttr.rx "1.2", SAttr.fill "#0f172a" ] []

                -- Wide sculpted GT bodywork
                , Svg.rect [ SAttr.x "-16.2", SAttr.y "-8.4", SAttr.width "32.4", SAttr.height "16.8", SAttr.rx "4.6", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "1.1" ] []

                -- Subtle flared fender highlights
                , Svg.rect [ SAttr.x "6.5", SAttr.y "-8.0", SAttr.width "6.2", SAttr.height "1.3", SAttr.rx "0.6", SAttr.fill "#ffffff", SAttr.opacity "0.28" ] []
                , Svg.rect [ SAttr.x "-12.5", SAttr.y "-8.0", SAttr.width "6.6", SAttr.height "1.3", SAttr.rx "0.6", SAttr.fill "#ffffff", SAttr.opacity "0.28" ] []

                -- Twin racing stripes
                , Svg.rect [ SAttr.x "-15.8", SAttr.y "-2.8", SAttr.width "31.6", SAttr.height "2.1", SAttr.fill accent, SAttr.opacity "0.94" ] []
                , Svg.rect [ SAttr.x "-15.8", SAttr.y "0.7", SAttr.width "31.6", SAttr.height "2.1", SAttr.fill accent, SAttr.opacity "0.94" ] []

                -- Hood air intake vents
                , Svg.rect [ SAttr.x "7.5", SAttr.y "-5.4", SAttr.width "4.2", SAttr.height "1.7", SAttr.rx "0.5", SAttr.fill "#0f172a", SAttr.opacity "0.75" ] []
                , Svg.rect [ SAttr.x "7.5", SAttr.y "3.7", SAttr.width "4.2", SAttr.height "1.7", SAttr.rx "0.5", SAttr.fill "#0f172a", SAttr.opacity "0.75" ] []

                -- Side mirrors
                , Svg.rect [ SAttr.x "3.8", SAttr.y "-9.8", SAttr.width "2.2", SAttr.height "2.0", SAttr.rx "0.6", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.6" ] []
                , Svg.rect [ SAttr.x "3.8", SAttr.y "7.8", SAttr.width "2.2", SAttr.height "2.0", SAttr.rx "0.6", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.6" ] []

                -- Wrap-around tinted windshield & rear glass with diagonal reflection
                , Svg.rect [ SAttr.x "-8.8", SAttr.y "-6.2", SAttr.width "15.8", SAttr.height "12.4", SAttr.rx "3.0", SAttr.fill "#0f172a", SAttr.stroke "#334155", SAttr.strokeWidth "0.7" ] []
                , Svg.line [ SAttr.x1 "2.5", SAttr.y1 "-5.0", SAttr.x2 "5.6", SAttr.y2 "-1.2", SAttr.stroke "#94a3b8", SAttr.strokeWidth "1.2", SAttr.opacity "0.45" ] []
                , Svg.rect [ SAttr.x "-5.2", SAttr.y "-4.7", SAttr.width "8.0", SAttr.height "9.4", SAttr.rx "1.8", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.6" ] []
                , Svg.rect [ SAttr.x "-5.0", SAttr.y "-1.8", SAttr.width "7.6", SAttr.height "3.6", SAttr.fill accent, SAttr.opacity "0.85" ] []

                -- Carbon GT rear spoiler wing + struts
                , Svg.rect [ SAttr.x "-17.2", SAttr.y "-8.6", SAttr.width "3.4", SAttr.height "17.2", SAttr.rx "1", SAttr.fill "#0f172a", SAttr.stroke "#475569", SAttr.strokeWidth "0.7" ] []
                , Svg.rect [ SAttr.x "-16.8", SAttr.y "-8.4", SAttr.width "2.6", SAttr.height "1.6", SAttr.fill accent ] []
                , Svg.rect [ SAttr.x "-16.8", SAttr.y "6.8", SAttr.width "2.6", SAttr.height "1.6", SAttr.fill accent ] []

                -- Crisp LED headlights
                , Svg.rect [ SAttr.x "14.2", SAttr.y "-6.6", SAttr.width "2.1", SAttr.height "3.3", SAttr.rx "0.8", SAttr.fill "#fef9c3" ] []
                , Svg.rect [ SAttr.x "14.2", SAttr.y "3.3", SAttr.width "2.1", SAttr.height "3.3", SAttr.rx "0.8", SAttr.fill "#fef9c3" ] []

                -- Tail lights
                , Svg.rect [ SAttr.x "-16.3", SAttr.y "-6.6", SAttr.width "1.4", SAttr.height "3.2", SAttr.rx "0.5", SAttr.fill "#991b1b" ] []
                , Svg.rect [ SAttr.x "-16.3", SAttr.y "3.4", SAttr.width "1.4", SAttr.height "3.2", SAttr.rx "0.5", SAttr.fill "#991b1b" ] []
                ]

        FormulaV8 ->
            Svg.g []
                [ -- Drop shadow
                  Svg.rect [ SAttr.x "-16", SAttr.y "-6", SAttr.width "36", SAttr.height "18", SAttr.rx "4", SAttr.fill "#000000", SAttr.opacity "0.34" ] []

                -- Carbon double-wishbone suspension arms
                , Svg.line [ SAttr.x1 "10.5", SAttr.y1 "-7.5", SAttr.x2 "8.0", SAttr.y2 "0", SAttr.stroke "#1e293b", SAttr.strokeWidth "1.7" ] []
                , Svg.line [ SAttr.x1 "10.5", SAttr.y1 "7.5", SAttr.x2 "8.0", SAttr.y2 "0", SAttr.stroke "#1e293b", SAttr.strokeWidth "1.7" ] []
                , Svg.line [ SAttr.x1 "8.5", SAttr.y1 "-7.5", SAttr.x2 "11.5", SAttr.y2 "0", SAttr.stroke "#334155", SAttr.strokeWidth "1.1" ] []
                , Svg.line [ SAttr.x1 "8.5", SAttr.y1 "7.5", SAttr.x2 "11.5", SAttr.y2 "0", SAttr.stroke "#334155", SAttr.strokeWidth "1.1" ] []
                , Svg.line [ SAttr.x1 "-11.0", SAttr.y1 "-8.0", SAttr.x2 "-9.5", SAttr.y2 "0", SAttr.stroke "#1e293b", SAttr.strokeWidth "2.0" ] []
                , Svg.line [ SAttr.x1 "-11.0", SAttr.y1 "8.0", SAttr.x2 "-9.5", SAttr.y2 "0", SAttr.stroke "#1e293b", SAttr.strokeWidth "2.0" ] []

                -- Rear wide open-wheel GP slicks
                , renderWheel -11.0 -8.2 7.8 4.4 0 "#facc15"
                , renderWheel -11.0 8.2 7.8 4.4 0 "#facc15"

                -- Multi-element sculpted front wing with endplates
                , Svg.polygon [ SAttr.points "15.0,-8.8 18.2,-7.6 18.2,7.6 15.0,8.8 14.0,7.8 14.0,-7.8", SAttr.fill accent, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.8" ] []
                , Svg.rect [ SAttr.x "14.4", SAttr.y "-9.2", SAttr.width "4.2", SAttr.height "1.6", SAttr.rx "0.5", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.6" ] []
                , Svg.rect [ SAttr.x "14.4", SAttr.y "7.6", SAttr.width "4.2", SAttr.height "1.6", SAttr.rx "0.5", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.6" ] []

                -- Floor bargeboards / carbon undertray
                , Svg.rect [ SAttr.x "-11.0", SAttr.y "-6.8", SAttr.width "14.5", SAttr.height "13.6", SAttr.rx "2.4", SAttr.fill "#0f172a" ] []

                -- Sculpted aerodynamic sidepods with dark radiator intakes
                , Svg.polygon [ SAttr.points "3.5,-6.4 -9.5,-5.4 -11.5,-3.6 -11.5,3.6 -9.5,5.4 3.5,6.4 5.0,4.6 5.0,-4.6", SAttr.fill primary, SAttr.stroke "#0f172a", SAttr.strokeWidth "0.9" ] []
                , Svg.rect [ SAttr.x "3.0", SAttr.y "-5.6", SAttr.width "1.8", SAttr.height "2.6", SAttr.fill "#0f172a" ] []
                , Svg.rect [ SAttr.x "3.0", SAttr.y "3.0", SAttr.width "1.8", SAttr.height "2.6", SAttr.fill "#0f172a" ] []

                -- Needle nosecone & central monocoque
                , Svg.polygon
                    [ SAttr.points "17.8,-1.5 17.8,1.5 6.5,3.6 -13.5,3.2 -15.5,1.8 -15.5,-1.8 -13.5,-3.2 6.5,-3.6"
                    , SAttr.fill primary
                    , SAttr.stroke "#0f172a"
                    , SAttr.strokeWidth "0.95"
                    ]
                    []
                , Svg.polygon [ SAttr.points "16.5,-0.9 16.5,0.9 4.5,1.8 -12.5,1.2 -12.5,-1.2 4.5,-1.8", SAttr.fill accent, SAttr.opacity "0.92" ] []

                -- Deep cockpit, driver helmet, halo bar & overhead airbox intake
                , Svg.ellipse [ SAttr.cx "-0.5", SAttr.cy "0", SAttr.rx "4.6", SAttr.ry "2.6", SAttr.fill "#0f172a" ] []
                , Svg.circle [ SAttr.cx "-0.2", SAttr.cy "0", SAttr.r "2.4", SAttr.fill "#fde047", SAttr.stroke "#0f172a", SAttr.strokeWidth "0.6" ] []
                , Svg.path [ SAttr.d "M -2.5 -2.2 Q 3.8 -2.2 4.4 0 Q 3.8 2.2 -2.5 2.2", SAttr.fill "none", SAttr.stroke "#334155", SAttr.strokeWidth "0.9" ] []
                , Svg.rect [ SAttr.x "-6.8", SAttr.y "-1.4", SAttr.width "3.2", SAttr.height "2.8", SAttr.rx "1", SAttr.fill "#0f172a" ] []

                -- Dual-plane rear wing + endplates
                , Svg.rect [ SAttr.x "-18.4", SAttr.y "-8.8", SAttr.width "4.0", SAttr.height "17.6", SAttr.rx "1", SAttr.fill "#0f172a", SAttr.stroke accent, SAttr.strokeWidth "0.7" ] []
                , Svg.line [ SAttr.x1 "-16.5", SAttr.y1 "-8.2", SAttr.x2 "-16.5", SAttr.y2 "8.2", SAttr.stroke "#475569", SAttr.strokeWidth "0.8" ] []
                , Svg.rect [ SAttr.x "-18.6", SAttr.y "-9.2", SAttr.width "4.6", SAttr.height "1.6", SAttr.fill primary ] []
                , Svg.rect [ SAttr.x "-18.6", SAttr.y "7.6", SAttr.width "4.6", SAttr.height "1.6", SAttr.fill primary ] []

                -- Central FIA rain / brake light housing
                , Svg.rect [ SAttr.x "-16.6", SAttr.y "-1.1", SAttr.width "1.6", SAttr.height "2.2", SAttr.fill "#991b1b" ] []
                ]



-- OVERLAYS: MINIMAP, COUNTDOWN, PAUSE, RESULTS, TOUCH CONTROLS ----------------


viewMinimapOverlay : Model -> Html Msg
viewMinimapOverlay model =
    let
        tr =
            model.track

        w =
            tr.boundsMaxX - tr.boundsMinX

        h =
            tr.boundsMaxY - tr.boundsMinY

        vb =
            num tr.boundsMinX ++ " " ++ num tr.boundsMinY ++ " " ++ num w ++ " " ++ num h
    in
    div
        [ style "position" "absolute"
        , style "right" "14px"
        , style "bottom" "14px"
        , style "width" "175px"
        , style "height" "124px"
        , style "background" "rgba(15, 23, 42, 0.82)"
        , style "border" "2px solid #334155"
        , style "border-radius" "10px"
        , style "padding" "6px"
        , style "pointer-events" "none"
        ]
        [ Svg.svg [ SAttr.viewBox vb, SAttr.width "100%", SAttr.height "100%" ]
            (Lazy.lazy renderMinimapTrack tr
                :: List.map
                    (\c ->
                        Svg.circle
                            [ SAttr.cx (num c.pos.x)
                            , SAttr.cy (num c.pos.y)
                            , SAttr.r
                                (if c.driver == Human then
                                    "36"

                                 else
                                    "26"
                                )
                            , SAttr.fill
                                (if c.driver == Human then
                                    "#fde047"

                                 else
                                    c.color
                                )
                            , SAttr.stroke "#0f172a"
                            , SAttr.strokeWidth "8"
                            ]
                            []
                    )
                    model.cars
            )
        ]


renderMinimapTrack : Track -> Svg msg
renderMinimapTrack tr =
    Svg.path
        [ SAttr.d (trackCenterlinePath tr)
        , SAttr.fill "none"
        , SAttr.stroke "#64748b"
        , SAttr.strokeWidth (num (tr.roadHalfWidth * 1.9))
        , SAttr.strokeLinejoin "round"
        ]
        []


viewPhaseOverlay : Model -> Html Msg
viewPhaseOverlay model =
    case model.phase of
        Countdown rem ->
            let
                countNum =
                    ceiling rem

                label =
                    if countNum <= 0 then
                        "GO!"

                    else
                        String.fromInt countNum

                litLights =
                    clamp 0 3 (4 - countNum)
            in
            div
                [ style "position" "absolute"
                , style "inset" "0"
                , style "display" "flex"
                , style "flex-direction" "column"
                , style "align-items" "center"
                , style "justify-content" "center"
                , style "pointer-events" "none"
                ]
                [ div
                    [ style "background" "rgba(15, 23, 42, 0.88)"
                    , style "border" "2px solid #334155"
                    , style "border-radius" "14px"
                    , style "padding" "16px 28px"
                    , style "text-align" "center"
                    ]
                    [ div [ style "display" "flex", style "gap" "12px", style "justify-content" "center", style "margin-bottom" "8px" ]
                        (List.range 1 3
                            |> List.map
                                (\i ->
                                    div
                                        [ style "width" "26px"
                                        , style "height" "26px"
                                        , style "border-radius" "50%"
                                        , style "background"
                                            (if i <= litLights then
                                                "#ef4444"

                                             else
                                                "#1e293b"
                                            )
                                        , style "border" "2px solid #475569"
                                        , style "box-shadow"
                                            (if i <= litLights then
                                                "0 0 14px #ef4444"

                                             else
                                                "none"
                                            )
                                        ]
                                        []
                                )
                        )
                    , div
                        [ style "font-family" "monospace"
                        , style "font-size" "44px"
                        , style "font-weight" "900"
                        , style "color" "#fde047"
                        , style "line-height" "1"
                        ]
                        [ text label ]
                    , div [ style "font-size" "11px", style "color" "#94a3b8", style "margin-top" "4px" ]
                        [ text "Hold W / ↑ to launch!" ]
                    ]
                ]

        Racing ->
            if model.raceTime < 0.85 then
                div
                    [ style "position" "absolute"
                    , style "top" "18%"
                    , style "left" "50%"
                    , style "transform" "translateX(-50%)"
                    , style "pointer-events" "none"
                    , style "font-family" "monospace"
                    , style "font-size" "52px"
                    , style "font-weight" "900"
                    , style "color" "#22c55e"
                    , style "text-shadow" "0 4px 16px rgba(0,0,0,0.7)"
                    ]
                    [ text "GO!" ]

            else
                text ""

        Finished ->
            viewResultsOverlay model


viewPauseOverlay : Html Msg
viewPauseOverlay =
    div
        [ style "position" "absolute"
        , style "inset" "0"
        , style "background" "rgba(9, 15, 26, 0.72)"
        , style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "center"
        ]
        [ div
            [ style "background" "#111c33"
            , style "border" "2px solid #334155"
            , style "border-radius" "14px"
            , style "padding" "24px 32px"
            , style "text-align" "center"
            , style "min-width" "260px"
            ]
            [ h2 [ style "margin" "0 0 16px 0", style "color" "#f8fafc", style "letter-spacing" "1.5px" ]
                [ text "PAUSED" ]
            , div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
                [ primaryModalBtn "#22c55e" "#052e16" "Resume Race (P)" TogglePause
                , primaryModalBtn "#38bdf8" "#082f49" "Restart Race (R)" RestartRace
                , primaryModalBtn "#334155" "#f8fafc" "Back to Garage" BackToSetup
                ]
            ]
        ]


viewResultsOverlay : Model -> Html Msg
viewResultsOverlay model =
    let
        ranked =
            Game.standings model.cars

        rank =
            Game.playerPosition model

        headline =
            case rank of
                1 ->
                    "1ST PLACE — VICTORY!"

                2 ->
                    "2ND PLACE — PODIUM!"

                3 ->
                    "3RD PLACE — PODIUM!"

                _ ->
                    "FINISHED P" ++ String.fromInt rank
    in
    div
        [ style "position" "absolute"
        , style "inset" "0"
        , style "background" "rgba(9, 15, 26, 0.78)"
        , style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "padding" "16px"
        ]
        [ div
            [ style "background" "#111c33"
            , style "border" "2px solid #38bdf8"
            , style "border-radius" "14px"
            , style "padding" "22px 26px"
            , style "width" "100%"
            , style "max-width" "540px"
            ]
            [ div [ style "text-align" "center", style "margin-bottom" "14px" ]
                [ div [ style "font-size" "11px", style "color" "#94a3b8", style "font-weight" "800", style "letter-spacing" "1.2px" ]
                    [ text (model.track.name ++ " · " ++ vehicleName model.selectedVehicle) ]
                , h2 [ style "margin" "4px 0 0 0", style "font-size" "24px", style "color" "#fde047", style "font-weight" "900" ]
                    [ text headline ]
                ]
            , table
                [ style "width" "100%"
                , style "border-collapse" "collapse"
                , style "font-size" "13px"
                , style "margin-bottom" "18px"
                ]
                [ thead []
                    [ tr [ style "border-bottom" "1px solid #334155", style "color" "#94a3b8", style "font-size" "11px" ]
                        [ th [ style "text-align" "left", style "padding" "6px" ] [ text "POS" ]
                        , th [ style "text-align" "left", style "padding" "6px" ] [ text "DRIVER" ]
                        , th [ style "text-align" "right", style "padding" "6px" ] [ text "BEST LAP" ]
                        , th [ style "text-align" "right", style "padding" "6px" ] [ text "TOTAL" ]
                        , th [ style "text-align" "right", style "padding" "6px" ] [ text "HITS" ]
                        ]
                    ]
                , tbody []
                    (List.indexedMap
                        (\i c ->
                            let
                                isYou =
                                    c.driver == Human
                            in
                            tr
                                [ style "background"
                                    (if isYou then
                                        "rgba(56, 189, 248, 0.16)"

                                     else
                                        "transparent"
                                    )
                                , style "border-bottom" "1px solid #1e293b"
                                , style "font-weight"
                                    (if isYou then
                                        "800"

                                     else
                                        "400"
                                    )
                                ]
                                [ td [ style "padding" "7px 6px", style "font-family" "monospace", style "color" "#fde047" ]
                                    [ text ("P" ++ String.fromInt (i + 1)) ]
                                , td [ style "padding" "7px 6px", style "display" "flex", style "align-items" "center", style "gap" "8px" ]
                                    [ span
                                        [ style "display" "inline-block"
                                        , style "width" "10px"
                                        , style "height" "10px"
                                        , style "border-radius" "50%"
                                        , style "background" c.color
                                        ]
                                        []
                                    , text c.name
                                    ]
                                , td [ style "padding" "7px 6px", style "text-align" "right", style "font-family" "monospace", style "color" "#22c55e" ]
                                    [ text (Maybe.map Game.formatTime c.bestLapTime |> Maybe.withDefault "--:--.--") ]
                                , td [ style "padding" "7px 6px", style "text-align" "right", style "font-family" "monospace" ]
                                    [ text
                                        (case c.finishTime of
                                            Just t ->
                                                Game.formatTime t

                                            Nothing ->
                                                "Lap " ++ String.fromInt c.lap
                                        )
                                    ]
                                , td [ style "padding" "7px 6px", style "text-align" "right", style "font-family" "monospace", style "color" "#94a3b8" ]
                                    [ text (String.fromInt c.collisionsCount) ]
                                ]
                        )
                        ranked
                    )
                ]
            , div [ style "display" "flex", style "gap" "10px" ]
                [ primaryModalBtn "#22c55e" "#052e16" "Race Again" RestartRace
                , primaryModalBtn "#38bdf8" "#082f49" "Garage & Upgrades" BackToSetup
                ]
            ]
        ]


primaryModalBtn : String -> String -> String -> Msg -> Html Msg
primaryModalBtn bg fg label msg =
    button
        [ Events.onClick msg
        , style "flex" "1"
        , style "background" bg
        , style "color" fg
        , style "border" "none"
        , style "border-radius" "8px"
        , style "padding" "11px 16px"
        , style "font-size" "14px"
        , style "font-weight" "900"
        , style "cursor" "pointer"
        ]
        [ text label ]


viewTouchControls : Model -> Html Msg
viewTouchControls model =
    div
        [ style "position" "absolute"
        , style "left" "16px"
        , style "right" "205px"
        , style "bottom" "16px"
        , style "display" "flex"
        , style "justify-content" "space-between"
        , style "align-items" "flex-end"
        , style "pointer-events" "none"
        ]
        [ div [ style "display" "flex", style "gap" "10px", style "pointer-events" "auto" ]
            [ touchPadBtn "◀" "left" model.keys.left "#334155"
            , touchPadBtn "▶" "right" model.keys.right "#334155"
            ]
        , div [ style "display" "flex", style "gap" "10px", style "pointer-events" "auto" ]
            [ touchPadBtn "DRIFT" "drift" model.keys.handbrake "#a855f7"
            , touchPadBtn "BRAKE" "brake" model.keys.down "#dc2626"
            , touchPadBtn "GAS" "gas" model.keys.up "#16a34a"
            ]
        ]


touchPadBtn : String -> String -> Bool -> String -> Html Msg
touchPadBtn label ctrl active bg =
    button
        [ Events.onMouseDown (TouchControl ctrl True)
        , Events.onMouseUp (TouchControl ctrl False)
        , Events.onMouseLeave (TouchControl ctrl False)
        , Events.preventDefaultOn "touchstart" (Decode.succeed ( TouchControl ctrl True, True ))
        , Events.preventDefaultOn "touchend" (Decode.succeed ( TouchControl ctrl False, True ))
        , style "min-width" "64px"
        , style "height" "56px"
        , style "border-radius" "12px"
        , style "border" "2px solid rgba(255,255,255,0.35)"
        , style "background" bg
        , style "opacity"
            (if active then
                "1.0"

             else
                "0.72"
            )
        , style "color" "#ffffff"
        , style "font-weight" "900"
        , style "font-size" "14px"
        , style "cursor" "pointer"
        ]
        [ text label ]



-- SVG HELPERS -----------------------------------------------------------------


trackCenterlinePath : Track -> String
trackCenterlinePath tr =
    case tr.segments of
        [] ->
            ""

        first :: rest ->
            let
                startCmd =
                    "M " ++ num first.p0.x ++ " " ++ num first.p0.y

                lines =
                    List.map (\s -> "L " ++ num s.p1.x ++ " " ++ num s.p1.y) (first :: rest)
            in
            String.join " " (startCmd :: lines) ++ " Z"


num : Float -> String
num f =
    String.fromFloat (toFloat (round (f * 10.0)) / 10.0)


num2 : Float -> String
num2 f =
    String.fromFloat (toFloat (round (f * 100.0)) / 100.0)
