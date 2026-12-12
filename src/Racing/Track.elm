module Racing.Track exposing
    ( SurfaceQuery
    , buildTrack
    , getTrack
    , pointAtDist
    , queryTrack
    , startingGrid
    , surfaceAt
    , surfaceProps
    , wrapDist
    )

{-| Three asphalt racing circuits with curbs, grass verges, sand/gravel traps,
and solid barrier bands.

All tracks are built from closed Catmull-Rom splines sampled into line segments.
Because both physics (`surfaceAt` / barrier distance) and SVG rendering use the
exact same distance field from the centerline polyline and sand trap capsules,
visual boundaries and physical surfaces match pixel-for-pixel.

-}

import Racing.Model
    exposing
        ( SandTrap
        , SceneryItem(..)
        , Surface(..)
        , SurfaceProps
        , Track
        , TrackId(..)
        , TrackSegment
        , Vec2
        )


type alias SurfaceQuery =
    { surface : Surface
    , dist : Float
    , signedDist : Float
    , closest : Vec2
    , normalToCenter : Vec2
    , tangent : Vec2
    , trackDist : Float
    , segment : TrackSegment
    }


{-| Surface physical characteristics:
  - grip: lateral & braking tire friction multiplier
  - rollingDrag: continuous velocity damping (s^-1)
  - traction: engine drive multiplier
  - curbJitter: mild steering/rumble perturbation on curbs
  - skidColor: color of tire marks left when sliding on this surface
-}
surfaceProps : Surface -> SurfaceProps
surfaceProps surf =
    case surf of
        Asphalt ->
            { grip = 1.0
            , rollingDrag = 0.22
            , traction = 1.0
            , curbJitter = 0.0
            , skidColor = "#14161c"
            }

        Curb ->
            { grip = 0.84
            , rollingDrag = 0.34
            , traction = 0.92
            , curbJitter = 0.9
            , skidColor = "#2a1b1b"
            }

        Grass ->
            { grip = 0.44
            , rollingDrag = 1.65
            , traction = 0.62
            , curbJitter = 0.35
            , skidColor = "#2c4c22"
            }

        Sand ->
            { grip = 0.34
            , rollingDrag = 3.5
            , traction = 0.42
            , curbJitter = 0.55
            , skidColor = "#a8834b"
            }

        Barrier ->
            { grip = 0.35
            , rollingDrag = 2.0
            , traction = 0.4
            , curbJitter = 0.0
            , skidColor = "#14161c"
            }


getTrack : TrackId -> Track
getTrack tid =
    case tid of
        SunsetSpeedway ->
            sunsetSpeedway

        ApexCircuit ->
            apexCircuit

        CanyonClub ->
            canyonClub

        MonzaTemple ->
            monzaTemple

        SuzukaEsses ->
            suzukaEsses

        HarborStreet ->
            harborStreet


sunsetSpeedway : Track
sunsetSpeedway =
    let
        controls =
            [ { x = 520, y = 740 }
            , { x = 840, y = 740 }
            , { x = 1130, y = 690 }
            , { x = 1245, y = 490 }
            , { x = 1110, y = 265 }
            , { x = 860, y = 205 }
            , { x = 560, y = 245 }
            , { x = 310, y = 210 }
            , { x = 145, y = 390 }
            , { x = 235, y = 655 }
            ]

        sandZones =
            [ ( 0.17, 0.34 )
            , ( 0.67, 0.85 )
            ]

        trees =
            [ { pos = { x = 400, y = 455 }, size = 21, kind = 0 }
            , { pos = { x = 445, y = 490 }, size = 16, kind = 1 }
            , { pos = { x = 515, y = 515 }, size = 23, kind = 0 }
            , { pos = { x = 605, y = 465 }, size = 18, kind = 1 }
            , { pos = { x = 695, y = 480 }, size = 24, kind = 0 }
            , { pos = { x = 785, y = 515 }, size = 19, kind = 1 }
            , { pos = { x = 875, y = 475 }, size = 22, kind = 0 }
            , { pos = { x = 945, y = 495 }, size = 16, kind = 1 }
            , { pos = { x = 150, y = 110 }, size = 22, kind = 0 }
            , { pos = { x = 195, y = 95 }, size = 17, kind = 1 }
            , { pos = { x = 1235, y = 120 }, size = 23, kind = 0 }
            , { pos = { x = 1285, y = 155 }, size = 16, kind = 1 }
            , { pos = { x = 1285, y = 805 }, size = 21, kind = 0 }
            , { pos = { x = 1235, y = 835 }, size = 17, kind = 1 }
            , { pos = { x = 110, y = 785 }, size = 23, kind = 0 }
            , { pos = { x = 155, y = 825 }, size = 16, kind = 1 }
            , { pos = { x = 555, y = 78 }, size = 20, kind = 1 }
            , { pos = { x = 890, y = 55 }, size = 19, kind = 0 }
            ]
        scenery =
            [ Tribune { pos = { x = 675, y = 55 }, angle = 0, width = 165, awningColor = "#0284c7" }
            , Tribune { pos = { x = 1385, y = 665 }, angle = -0.95, width = 140, awningColor = "#d97706" }
            , ParkingLot { pos = { x = 350, y = 895 }, angle = 0, rows = 2, cols = 6 }
            , ParkingLot { pos = { x = 980, y = 895 }, angle = 0, rows = 2, cols = 5 }
            , FoodTruck { pos = { x = 515, y = 892 }, angle = 0, color = "#f59e0b", stripeColor = "#ffffff" }
            , FoodTruck { pos = { x = 562, y = 892 }, angle = 0.08, color = "#06b6d4", stripeColor = "#fef08a" }
            , PaddockTent { pos = { x = 700, y = 575 }, angle = 0, color = "#ef4444" }
            , PaddockTent { pos = { x = 760, y = 575 }, angle = 0, color = "#3b82f6" }
            , PaddockTent { pos = { x = 820, y = 575 }, angle = 0, color = "#10b981" }
            , MarshalPost { pos = { x = 1095, y = 475 }, angle = 0 }
            , MarshalPost { pos = { x = 290, y = 435 }, angle = 0 }
            ]
    in
    buildTrack
        { id = SunsetSpeedway
        , name = "Sunset Speedway"
        , subtitle = "High-speed tri-oval with deep outer sand traps"
        , difficulty = "Fast"
        , roadHalfWidth = 56
        , curbWidth = 10
        , barrierDist = 110
        , controls = controls
        , subdivisions = 6
        , sandZones = sandZones
        , decorTrees = trees
        , grandstandSide = 1.0
        , scenery = scenery
        }


apexCircuit : Track
apexCircuit =
    let
        controls =
            [ { x = 460, y = 180 }
            , { x = 820, y = 180 }
            , { x = 1135, y = 195 }
            , { x = 1255, y = 345 }
            , { x = 1140, y = 515 }
            , { x = 940, y = 480 }
            , { x = 815, y = 635 }
            , { x = 935, y = 815 }
            , { x = 640, y = 865 }
            , { x = 365, y = 775 }
            , { x = 295, y = 575 }
            , { x = 175, y = 415 }
            , { x = 230, y = 225 }
            ]

        sandZones =
            [ ( 0.16, 0.28 )
            , ( 0.52, 0.63 )
            , ( 0.82, 0.92 )
            ]

        trees =
            [ { pos = { x = 530, y = 415 }, size = 22, kind = 0 }
            , { pos = { x = 585, y = 445 }, size = 17, kind = 1 }
            , { pos = { x = 640, y = 465 }, size = 23, kind = 0 }
            , { pos = { x = 490, y = 525 }, size = 19, kind = 1 }
            , { pos = { x = 560, y = 565 }, size = 21, kind = 0 }
            , { pos = { x = 610, y = 635 }, size = 16, kind = 1 }
            , { pos = { x = 1095, y = 735 }, size = 22, kind = 0 }
            , { pos = { x = 1150, y = 705 }, size = 17, kind = 1 }
            , { pos = { x = 1245, y = 690 }, size = 23, kind = 0 }
            , { pos = { x = 95, y = 145 }, size = 22, kind = 0 }
            , { pos = { x = 135, y = 115 }, size = 16, kind = 1 }
            , { pos = { x = 115, y = 765 }, size = 21, kind = 0 }
            , { pos = { x = 160, y = 810 }, size = 17, kind = 1 }
            , { pos = { x = 365, y = 945 }, size = 22, kind = 1 }
            , { pos = { x = 425, y = 965 }, size = 16, kind = 0 }
            , { pos = { x = 1295, y = 115 }, size = 22, kind = 0 }
            , { pos = { x = 1340, y = 155 }, size = 17, kind = 1 }
            ]
        scenery =
            [ Tribune { pos = { x = 1385, y = 340 }, angle = 1.57, width = 145, awningColor = "#0284c7" }
            , Tribune { pos = { x = 860, y = 990 }, angle = -0.15, width = 155, awningColor = "#16a34a" }
            , ParkingLot { pos = { x = 270, y = 42 }, angle = 0, rows = 2, cols = 6 }
            , ParkingLot { pos = { x = 1045, y = 48 }, angle = 0, rows = 2, cols = 5 }
            , FoodTruck { pos = { x = 795, y = 44 }, angle = 0, color = "#ef4444", stripeColor = "#fde047" }
            , FoodTruck { pos = { x = 845, y = 44 }, angle = -0.06, color = "#10b981", stripeColor = "#ffffff" }
            , FoodTruck { pos = { x = 675, y = 525 }, angle = 0.25, color = "#f97316", stripeColor = "#fff7ed" }
            , PaddockTent { pos = { x = 735, y = 340 }, angle = 0, color = "#3b82f6" }
            , PaddockTent { pos = { x = 795, y = 340 }, angle = 0, color = "#eab308" }
            , MarshalPost { pos = { x = 1095, y = 365 }, angle = 0 }
            , MarshalPost { pos = { x = 665, y = 720 }, angle = 0 }
            ]
    in
    buildTrack
        { id = ApexCircuit
        , name = "Apex GP"
        , subtitle = "Classic Grand Prix: heavy braking, S-curves & hairpins"
        , difficulty = "Balanced"
        , roadHalfWidth = 48
        , curbWidth = 10
        , barrierDist = 96
        , controls = controls
        , subdivisions = 5
        , sandZones = sandZones
        , decorTrees = trees
        , grandstandSide = -1.0
        , scenery = scenery
        }


canyonClub : Track
canyonClub =
    let
        controls =
            [ { x = 430, y = 170 }
            , { x = 760, y = 170 }
            , { x = 1055, y = 185 }
            , { x = 1165, y = 325 }
            , { x = 955, y = 395 }
            , { x = 765, y = 445 }
            , { x = 975, y = 590 }
            , { x = 1140, y = 735 }
            , { x = 885, y = 870 }
            , { x = 595, y = 840 }
            , { x = 505, y = 655 }
            , { x = 315, y = 755 }
            , { x = 165, y = 605 }
            , { x = 215, y = 365 }
            , { x = 260, y = 200 }
            ]

        sandZones =
            [ ( 0.14, 0.24 )
            , ( 0.44, 0.54 )
            , ( 0.72, 0.81 )
            ]

        trees =
            [ { pos = { x = 440, y = 365 }, size = 20, kind = 0 }
            , { pos = { x = 490, y = 390 }, size = 16, kind = 1 }
            , { pos = { x = 555, y = 395 }, size = 22, kind = 0 }
            , { pos = { x = 715, y = 670 }, size = 21, kind = 1 }
            , { pos = { x = 765, y = 695 }, size = 16, kind = 0 }
            , { pos = { x = 1275, y = 525 }, size = 22, kind = 0 }
            , { pos = { x = 1310, y = 565 }, size = 17, kind = 1 }
            , { pos = { x = 95, y = 235 }, size = 21, kind = 0 }
            , { pos = { x = 90, y = 285 }, size = 16, kind = 1 }
            , { pos = { x = 95, y = 855 }, size = 22, kind = 0 }
            , { pos = { x = 145, y = 890 }, size = 17, kind = 1 }
            , { pos = { x = 735, y = 975 }, size = 20, kind = 1 }
            , { pos = { x = 1275, y = 130 }, size = 22, kind = 0 }
            , { pos = { x = 1315, y = 170 }, size = 16, kind = 1 }
            ]
        scenery =
            [ Tribune { pos = { x = 1280, y = 315 }, angle = 1.57, width = 135, awningColor = "#d97706" }
            , Tribune { pos = { x = 1040, y = 975 }, angle = -0.32, width = 140, awningColor = "#7c3aed" }
            , ParkingLot { pos = { x = 235, y = 45 }, angle = 0, rows = 2, cols = 5 }
            , ParkingLot { pos = { x = 925, y = 48 }, angle = 0, rows = 2, cols = 5 }
            , FoodTruck { pos = { x = 710, y = 44 }, angle = 0, color = "#ec4899", stripeColor = "#ffffff" }
            , FoodTruck { pos = { x = 758, y = 44 }, angle = 0.05, color = "#06b6d4", stripeColor = "#ffffff" }
            , PaddockTent { pos = { x = 615, y = 305 }, angle = 0, color = "#ef4444" }
            , PaddockTent { pos = { x = 675, y = 305 }, angle = 0, color = "#22c55e" }
            , MarshalPost { pos = { x = 865, y = 545 }, angle = 0 }
            , MarshalPost { pos = { x = 395, y = 555 }, angle = 0 }
            ]
    in
    buildTrack
        { id = CanyonClub
        , name = "Canyon Hairpins"
        , subtitle = "Tight technical circuit with close bands & hairpin traps"
        , difficulty = "Technical"
        , roadHalfWidth = 43
        , curbWidth = 9
        , barrierDist = 82
        , controls = controls
        , subdivisions = 5
        , sandZones = sandZones
        , decorTrees = trees
        , grandstandSide = -1.0
        , scenery = scenery
        }


monzaTemple : Track
monzaTemple =
    let
        -- High-speed GP circuit inspired by Monza:
        -- long main straight, tight braking chicane, flat-out Curva Grande,
        -- double-apex Lesmo, back straight, Ascari S-chicane, wide Parabolica.
        controls =
            [ { x = 440, y = 210 }
            , { x = 840, y = 210 }
            , { x = 1230, y = 210 }
            , { x = 1525, y = 225 }
            , { x = 1665, y = 305 }
            , { x = 1605, y = 450 }
            , { x = 1805, y = 540 }
            , { x = 1875, y = 745 }
            , { x = 1795, y = 965 }
            , { x = 1555, y = 1045 }
            , { x = 1320, y = 1005 }
            , { x = 1125, y = 1110 }
            , { x = 810, y = 1110 }
            , { x = 605, y = 1055 }
            , { x = 505, y = 910 }
            , { x = 335, y = 985 }
            , { x = 165, y = 855 }
            , { x = 140, y = 570 }
            , { x = 210, y = 315 }
            ]

        sandZones =
            [ ( 0.17, 0.25 )
            , ( 0.44, 0.54 )
            , ( 0.72, 0.80 )
            , ( 0.86, 0.94 )
            ]

        trees =
            [ { pos = { x = 490, y = 520 }, size = 24, kind = 0 }
            , { pos = { x = 550, y = 560 }, size = 18, kind = 1 }
            , { pos = { x = 610, y = 515 }, size = 22, kind = 0 }
            , { pos = { x = 760, y = 690 }, size = 25, kind = 0 }
            , { pos = { x = 825, y = 735 }, size = 19, kind = 1 }
            , { pos = { x = 900, y = 680 }, size = 23, kind = 0 }
            , { pos = { x = 1165, y = 530 }, size = 24, kind = 1 }
            , { pos = { x = 1235, y = 565 }, size = 20, kind = 0 }
            , { pos = { x = 1300, y = 520 }, size = 22, kind = 1 }
            , { pos = { x = 1410, y = 730 }, size = 24, kind = 0 }
            , { pos = { x = 1470, y = 775 }, size = 17, kind = 1 }
            , { pos = { x = 135, y = 115 }, size = 23, kind = 0 }
            , { pos = { x = 190, y = 85 }, size = 18, kind = 1 }
            , { pos = { x = 1835, y = 185 }, size = 24, kind = 0 }
            , { pos = { x = 1895, y = 230 }, size = 19, kind = 1 }
            , { pos = { x = 1895, y = 1135 }, size = 23, kind = 0 }
            , { pos = { x = 145, y = 1125 }, size = 22, kind = 1 }
            ]

        scenery =
            [ Tribune { pos = { x = 1090, y = 70 }, angle = 0, width = 185, awningColor = "#0284c7" }
            , Tribune { pos = { x = 1785, y = 315 }, angle = 1.35, width = 155, awningColor = "#dc2626" }
            , Tribune { pos = { x = 965, y = 1245 }, angle = 0, width = 180, awningColor = "#16a34a" }
            , Tribune { pos = { x = 25, y = 580 }, angle = 1.57, width = 165, awningColor = "#d97706" }
            , ParkingLot { pos = { x = 315, y = 62 }, angle = 0, rows = 2, cols = 7 }
            , ParkingLot { pos = { x = 1410, y = 62 }, angle = 0, rows = 2, cols = 6 }
            , ParkingLot { pos = { x = 975, y = 525 }, angle = 0, rows = 2, cols = 6 }
            , FoodTruck { pos = { x = 765, y = 66 }, angle = 0, color = "#ef4444", stripeColor = "#ffffff" }
            , FoodTruck { pos = { x = 815, y = 66 }, angle = 0.06, color = "#f59e0b", stripeColor = "#0f172a" }
            , FoodTruck { pos = { x = 865, y = 66 }, angle = -0.05, color = "#06b6d4", stripeColor = "#ffffff" }
            , FoodTruck { pos = { x = 670, y = 740 }, angle = 0.1, color = "#10b981", stripeColor = "#fef08a" }
            , PaddockTent { pos = { x = 660, y = 365 }, angle = 0, color = "#ef4444" }
            , PaddockTent { pos = { x = 725, y = 365 }, angle = 0, color = "#3b82f6" }
            , PaddockTent { pos = { x = 790, y = 365 }, angle = 0, color = "#eab308" }
            , PaddockTent { pos = { x = 855, y = 365 }, angle = 0, color = "#10b981" }
            , MarshalPost { pos = { x = 1470, y = 410 }, angle = 0 }
            , MarshalPost { pos = { x = 1650, y = 845 }, angle = 0 }
            , MarshalPost { pos = { x = 365, y = 655 }, angle = 0 }
            ]
    in
    buildTrack
        { id = MonzaTemple
        , name = "Monza Temple"
        , subtitle = "Historic GP: blazing straights, 2 chicanes, Lesmo & Parabolica"
        , difficulty = "GP Fast"
        , roadHalfWidth = 48
        , curbWidth = 10
        , barrierDist = 96
        , controls = controls
        , subdivisions = 5
        , sandZones = sandZones
        , decorTrees = trees
        , grandstandSide = -1.0
        , scenery = scenery
        }


suzukaEsses : Track
suzukaEsses =
    let
        -- Driver's GP circuit inspired by Suzuka:
        -- fast T1-T2, flowing 4-turn Esses snake, East Hairpin, fast back straight,
        -- double-apex Spoon curve, and final Casio braking chicane.
        controls =
            [ { x = 440, y = 200 }
            , { x = 820, y = 200 }
            , { x = 1185, y = 200 }
            , { x = 1505, y = 215 }
            , { x = 1710, y = 325 }
            , { x = 1640, y = 495 }
            , { x = 1410, y = 545 }
            , { x = 1485, y = 725 }
            , { x = 1270, y = 795 }
            , { x = 1460, y = 985 }
            , { x = 1755, y = 1020 }
            , { x = 1795, y = 1215 }
            , { x = 1480, y = 1280 }
            , { x = 1140, y = 1190 }
            , { x = 815, y = 1255 }
            , { x = 495, y = 1210 }
            , { x = 245, y = 1085 }
            , { x = 175, y = 860 }
            , { x = 235, y = 625 }
            , { x = 445, y = 515 }
            , { x = 245, y = 355 }
            , { x = 275, y = 215 }
            ]

        sandZones =
            [ ( 0.14, 0.22 )
            , ( 0.42, 0.51 )
            , ( 0.67, 0.77 )
            , ( 0.87, 0.94 )
            ]

        trees =
            [ { pos = { x = 675, y = 485 }, size = 23, kind = 0 }
            , { pos = { x = 740, y = 520 }, size = 18, kind = 1 }
            , { pos = { x = 810, y = 480 }, size = 25, kind = 0 }
            , { pos = { x = 955, y = 625 }, size = 22, kind = 1 }
            , { pos = { x = 1025, y = 665 }, size = 18, kind = 0 }
            , { pos = { x = 575, y = 815 }, size = 24, kind = 0 }
            , { pos = { x = 640, y = 865 }, size = 19, kind = 1 }
            , { pos = { x = 720, y = 835 }, size = 22, kind = 0 }
            , { pos = { x = 1085, y = 965 }, size = 23, kind = 1 }
            , { pos = { x = 1150, y = 995 }, size = 17, kind = 0 }
            , { pos = { x = 1845, y = 655 }, size = 24, kind = 0 }
            , { pos = { x = 1895, y = 710 }, size = 18, kind = 1 }
            , { pos = { x = 115, y = 120 }, size = 23, kind = 0 }
            , { pos = { x = 105, y = 1235 }, size = 22, kind = 1 }
            , { pos = { x = 1925, y = 1300 }, size = 23, kind = 0 }
            ]

        scenery =
            [ Tribune { pos = { x = 1080, y = 62 }, angle = 0, width = 180, awningColor = "#dc2626" }
            , Tribune { pos = { x = 1840, y = 345 }, angle = 1.4, width = 150, awningColor = "#0284c7" }
            , Tribune { pos = { x = 1925, y = 1130 }, angle = 1.57, width = 150, awningColor = "#7c3aed" }
            , Tribune { pos = { x = 355, y = 1325 }, angle = 0.25, width = 165, awningColor = "#16a34a" }
            , ParkingLot { pos = { x = 285, y = 55 }, angle = 0, rows = 2, cols = 6 }
            , ParkingLot { pos = { x = 1415, y = 58 }, angle = 0, rows = 2, cols = 6 }
            , ParkingLot { pos = { x = 865, y = 740 }, angle = 0, rows = 2, cols = 6 }
            , FoodTruck { pos = { x = 760, y = 58 }, angle = 0, color = "#f97316", stripeColor = "#ffffff" }
            , FoodTruck { pos = { x = 810, y = 58 }, angle = -0.05, color = "#ec4899", stripeColor = "#fef08a" }
            , FoodTruck { pos = { x = 860, y = 58 }, angle = 0.04, color = "#38bdf8", stripeColor = "#0f172a" }
            , FoodTruck { pos = { x = 975, y = 755 }, angle = 0.15, color = "#22c55e", stripeColor = "#ffffff" }
            , PaddockTent { pos = { x = 670, y = 355 }, angle = 0, color = "#3b82f6" }
            , PaddockTent { pos = { x = 735, y = 355 }, angle = 0, color = "#ef4444" }
            , PaddockTent { pos = { x = 800, y = 355 }, angle = 0, color = "#10b981" }
            , PaddockTent { pos = { x = 865, y = 355 }, angle = 0, color = "#f59e0b" }
            , MarshalPost { pos = { x = 1235, y = 575 }, angle = 0 }
            , MarshalPost { pos = { x = 1585, y = 1140 }, angle = 0 }
            , MarshalPost { pos = { x = 445, y = 1020 }, angle = 0 }
            ]
    in
    buildTrack
        { id = SuzukaEsses
        , name = "Suzuka Figure-S"
        , subtitle = "Flowing S-curve Esses, East Hairpin, Spoon & Casio chicane"
        , difficulty = "GP Tech"
        , roadHalfWidth = 46
        , curbWidth = 10
        , barrierDist = 92
        , controls = controls
        , subdivisions = 5
        , sandZones = sandZones
        , decorTrees = trees
        , grandstandSide = -1.0
        , scenery = scenery
        }


harborStreet : Track
harborStreet =
    let
        -- Tight street circuit inspired by Monaco & Baku:
        -- 90-degree Sainte-Devote, Casino sweep, Grand Hotel Hairpin,
        -- Tunnel straight, rapid Swimming-Pool chicane, and Rascasse.
        controls =
            [ { x = 420, y = 200 }
            , { x = 775, y = 200 }
            , { x = 1120, y = 200 }
            , { x = 1410, y = 215 }
            , { x = 1555, y = 325 }
            , { x = 1535, y = 530 }
            , { x = 1745, y = 635 }
            , { x = 1760, y = 855 }
            , { x = 1545, y = 980 }
            , { x = 1295, y = 865 }
            , { x = 1170, y = 665 }
            , { x = 965, y = 635 }
            , { x = 930, y = 850 }
            , { x = 1075, y = 1055 }
            , { x = 850, y = 1180 }
            , { x = 560, y = 1155 }
            , { x = 440, y = 995 }
            , { x = 615, y = 830 }
            , { x = 445, y = 675 }
            , { x = 215, y = 735 }
            , { x = 155, y = 515 }
            , { x = 210, y = 285 }
            ]

        sandZones =
            [ ( 0.14, 0.21 )
            , ( 0.34, 0.41 )
            , ( 0.56, 0.63 )
            , ( 0.87, 0.94 )
            ]

        trees =
            [ { pos = { x = 720, y = 455 }, size = 21, kind = 0 }
            , { pos = { x = 775, y = 485 }, size = 16, kind = 1 }
            , { pos = { x = 1350, y = 540 }, size = 22, kind = 0 }
            , { pos = { x = 1395, y = 580 }, size = 17, kind = 1 }
            , { pos = { x = 755, y = 980 }, size = 20, kind = 0 }
            , { pos = { x = 125, y = 115 }, size = 21, kind = 0 }
            , { pos = { x = 1695, y = 170 }, size = 22, kind = 1 }
            , { pos = { x = 1865, y = 1040 }, size = 21, kind = 0 }
            , { pos = { x = 110, y = 980 }, size = 22, kind = 1 }
            ]

        scenery =
            [ Tribune { pos = { x = 1055, y = 78 }, angle = 0, width = 175, awningColor = "#0284c7" }
            , Tribune { pos = { x = 1675, y = 365 }, angle = 1.57, width = 145, awningColor = "#dc2626" }
            , Tribune { pos = { x = 1885, y = 745 }, angle = 1.57, width = 155, awningColor = "#eab308" }
            , Tribune { pos = { x = 725, y = 1295 }, angle = 0, width = 170, awningColor = "#10b981" }
            , Tribune { pos = { x = 45, y = 510 }, angle = 1.57, width = 150, awningColor = "#7c3aed" }
            , ParkingLot { pos = { x = 275, y = 68 }, angle = 0, rows = 2, cols = 6 }
            , ParkingLot { pos = { x = 1395, y = 72 }, angle = 0, rows = 2, cols = 5 }
            , ParkingLot { pos = { x = 1435, y = 1135 }, angle = 0, rows = 2, cols = 6 }
            , FoodTruck { pos = { x = 755, y = 72 }, angle = 0, color = "#f59e0b", stripeColor = "#ffffff" }
            , FoodTruck { pos = { x = 805, y = 72 }, angle = 0.05, color = "#ef4444", stripeColor = "#fef08a" }
            , FoodTruck { pos = { x = 855, y = 72 }, angle = -0.05, color = "#06b6d4", stripeColor = "#ffffff" }
            , FoodTruck { pos = { x = 1265, y = 1130 }, angle = 0.08, color = "#ec4899", stripeColor = "#ffffff" }
            , PaddockTent { pos = { x = 570, y = 345 }, angle = 0, color = "#ef4444" }
            , PaddockTent { pos = { x = 630, y = 345 }, angle = 0, color = "#3b82f6" }
            , PaddockTent { pos = { x = 690, y = 345 }, angle = 0, color = "#10b981" }
            , PaddockTent { pos = { x = 1095, y = 410 }, angle = 0, color = "#f59e0b" }
            , PaddockTent { pos = { x = 1155, y = 410 }, angle = 0, color = "#8b5cf6" }
            , MarshalPost { pos = { x = 1415, y = 385 }, angle = 0 }
            , MarshalPost { pos = { x = 1055, y = 845 }, angle = 0 }
            , MarshalPost { pos = { x = 345, y = 515 }, angle = 0 }
            ]
    in
    buildTrack
        { id = HarborStreet
        , name = "Harbor Street GP"
        , subtitle = "Tight street barriers, 90° bends, Grand Hairpin & dock chicane"
        , difficulty = "Street"
        , roadHalfWidth = 42
        , curbWidth = 9
        , barrierDist = 76
        , controls = controls
        , subdivisions = 5
        , sandZones = sandZones
        , decorTrees = trees
        , grandstandSide = -1.0
        , scenery = scenery
        }


type alias TrackConfig =
    { id : TrackId
    , name : String
    , subtitle : String
    , difficulty : String
    , roadHalfWidth : Float
    , curbWidth : Float
    , barrierDist : Float
    , controls : List Vec2
    , subdivisions : Int
    , sandZones : List ( Float, Float )
    , decorTrees : List { pos : Vec2, size : Float, kind : Int }
    , grandstandSide : Float
    , scenery : List SceneryItem
    }


buildTrack : TrackConfig -> Track
buildTrack cfg =
    let
        pts =
            sampleClosedCatmullRom cfg.subdivisions cfg.controls

        rawSegments =
            buildSegments pts

        curvatures =
            computeCurvatures rawSegments

        baseSegments =
            List.map2
                (\seg ( curv, _ ) ->
                    { seg
                        | curvature = curv
                        , hasCurb = curv > 0.085
                        , targetSpeedFactor = clamp 0.34 1.0 (1.08 - curv * 2.15)
                    }
                )
                rawSegments
                curvatures

        -- Propagate corner braking zones backward so AI brakes smoothly ahead of hairpins.
        smoothedSegments =
            propagateBraking 6 baseSegments

        totalLength =
            List.foldl (\s acc -> acc + s.len) 0 smoothedSegments

        sandTraps =
            buildSandTraps cfg totalLength smoothedSegments curvatures

        pad =
            cfg.barrierDist + 85

        minX =
            List.foldl (\p acc -> min acc p.x) 1.0e9 pts - pad

        minY =
            List.foldl (\p acc -> min acc p.y) 1.0e9 pts - pad

        maxX =
            List.foldl (\p acc -> max acc p.x) -1.0e9 pts + pad

        maxY =
            List.foldl (\p acc -> max acc p.y) -1.0e9 pts + pad

        startSeg =
            List.head smoothedSegments
                |> Maybe.withDefault
                    { index = 0
                    , p0 = { x = 500, y = 200 }
                    , p1 = { x = 600, y = 200 }
                    , dx = 100
                    , dy = 0
                    , len = 100
                    , tx = 1
                    , ty = 0
                    , nx = 0
                    , ny = 1
                    , startDist = 0
                    , hasCurb = False
                    , curvature = 0
                    , targetSpeedFactor = 1.0
                    }

        straightAngle =
            atan2 startSeg.ty startSeg.tx

        standDist =
            cfg.barrierDist + 42.0

        gsPos =
            { x = startSeg.p0.x + startSeg.tx * 70.0 + startSeg.nx * cfg.grandstandSide * standDist
            , y = startSeg.p0.y + startSeg.ty * 70.0 + startSeg.ny * cfg.grandstandSide * standDist
            }

        pitPos =
            { x = startSeg.p0.x + startSeg.tx * 70.0 - startSeg.nx * cfg.grandstandSide * (cfg.barrierDist + 36.0)
            , y = startSeg.p0.y + startSeg.ty * 70.0 - startSeg.ny * cfg.grandstandSide * (cfg.barrierDist + 36.0)
            }

        prelimTrack =
            { id = cfg.id
            , name = cfg.name
            , subtitle = cfg.subtitle
            , difficulty = cfg.difficulty
            , roadHalfWidth = cfg.roadHalfWidth
            , curbWidth = cfg.curbWidth
            , barrierDist = cfg.barrierDist
            , segments = smoothedSegments
            , totalLength = totalLength
            , sandTraps = sandTraps
            , boundsMinX = minX
            , boundsMinY = minY
            , boundsMaxX = maxX
            , boundsMaxY = maxY
            , decorTrees = []
            , tireWalls = []
            , grandstand = { pos = gsPos, angle = straightAngle, width = 185.0 }
            , pitBuilding = { pos = pitPos, angle = straightAngle, width = 150.0 }
            , scenery = []
            }

        safeTrees =
            List.filter
                (\t -> (queryTrack prelimTrack t.pos).dist > cfg.barrierDist + t.size + 8.0)
                cfg.decorTrees

        tireWalls =
            buildTireWalls cfg prelimTrack smoothedSegments curvatures

        autoBanners =
            buildAdBanners cfg prelimTrack smoothedSegments

        safeManualScenery =
            List.filter (isScenerySafe cfg.barrierDist prelimTrack) cfg.scenery
    in
    { prelimTrack
        | decorTrees = safeTrees
        , tireWalls = tireWalls
        , scenery = safeManualScenery ++ autoBanners
    }


{-| Verify a placed scenery item stays cleanly outside the barrier corridor.
-}
isScenerySafe : Float -> Track -> SceneryItem -> Bool
isScenerySafe barrierDist track item =
    let
        ( pos, margin ) =
            case item of
                Tribune t ->
                    ( t.pos, 26.0 )

                ParkingLot p ->
                    ( p.pos, 32.0 )

                FoodTruck f ->
                    ( f.pos, 18.0 )

                AdBanner b ->
                    ( b.pos, 9.0 )

                PaddockTent t ->
                    ( t.pos, 20.0 )

                MarshalPost m ->
                    ( m.pos, 14.0 )
    in
    (queryTrack track pos).dist > barrierDist + margin


{-| Place colorful motorsport sponsor ad banners along straightaway barriers,
aligned parallel to the track direction and outside the physical Armco wall.
-}
buildAdBanners : TrackConfig -> Track -> List TrackSegment -> List SceneryItem
buildAdBanners cfg track segs =
    let
        sponsors =
            [ ( "#dc2626", "#f8fafc", "APEX OIL" )
            , ( "#0284c7", "#fde047", "ELM GP" )
            , ( "#16a34a", "#f8fafc", "GRIP+" )
            , ( "#0f172a", "#f97316", "TURBO" )
            , ( "#7c3aed", "#f5d0fe", "NITRO" )
            , ( "#eab308", "#0f172a", "SLICKS" )
            ]

        sponsorAt idx =
            sponsors
                |> List.drop (modBy (List.length sponsors) idx)
                |> List.head
                |> Maybe.withDefault ( "#dc2626", "#f8fafc", "ELM GP" )

        bannerOffset =
            cfg.barrierDist + 16.0

        step seg ( count, acc ) =
            if seg.curvature < 0.055 && seg.index > 3 && modBy 5 seg.index == 0 then
                let
                    side =
                        if modBy 2 count == 0 then
                            1.0

                        else
                            -1.0

                    midX =
                        (seg.p0.x + seg.p1.x) * 0.5 + seg.nx * side * bannerOffset

                    midY =
                        (seg.p0.y + seg.p1.y) * 0.5 + seg.ny * side * bannerOffset

                    p =
                        { x = midX, y = midY }
                in
                if (queryTrack track p).dist > cfg.barrierDist + 10.5 then
                    let
                        ( bg, accent, lbl ) =
                            sponsorAt count
                    in
                    ( count + 1
                    , AdBanner
                        { pos = p
                        , angle = atan2 seg.ty seg.tx
                        , width = 58.0
                        , bgColor = bg
                        , accentColor = accent
                        , label = lbl
                        }
                        :: acc
                    )

                else
                    ( count, acc )

            else
                ( count, acc )
    in
    List.foldl step ( 0, [] ) segs
        |> Tuple.second
        |> List.reverse


{-| Place rows of red/white circular tire-barrier stacks along high-curvature
outer walls for authentic retro motorsport barrier visuals.
-}
buildTireWalls : TrackConfig -> Track -> List TrackSegment -> List ( Float, Float ) -> List { pos : Vec2, isRed : Bool }
buildTireWalls cfg track segs curvs =
    let
        wallOffset =
            cfg.barrierDist + 6.5

        step seg ( curv, signedTurn ) ( idx, acc ) =
            if curv > 0.095 then
                let
                    outSide =
                        if signedTurn >= 0 then
                            -1.0

                        else
                            1.0

                    samples =
                        [ 0.12, 0.37, 0.62, 0.87 ]

                    pts =
                        List.indexedMap
                            (\k t ->
                                let
                                    px =
                                        seg.p0.x + seg.dx * t + seg.nx * outSide * wallOffset

                                    py =
                                        seg.p0.y + seg.dy * t + seg.ny * outSide * wallOffset

                                    p =
                                        { x = px, y = py }
                                in
                                if (queryTrack track p).dist >= cfg.barrierDist + 1.5 then
                                    Just { pos = p, isRed = modBy 2 ((idx + k) // 3) == 0 }

                                else
                                    Nothing
                            )
                            samples
                            |> List.filterMap identity
                in
                ( idx + 4, pts ++ acc )

            else
                ( idx, acc )

        go ss cs state =
            case ( ss, cs ) of
                ( s :: rs, c :: rc ) ->
                    go rs rc (step s c state)

                _ ->
                    List.reverse (Tuple.second state)
    in
    go segs curvs ( 0, [] )


buildSandTraps : TrackConfig -> Float -> List TrackSegment -> List ( Float, Float ) -> List SandTrap
buildSandTraps cfg totalLength segs curvs =
    let
        runoffStart =
            cfg.roadHalfWidth + cfg.curbWidth

        runoffWidth =
            max 12.0 (cfg.barrierDist - runoffStart)

        offset =
            runoffStart + runoffWidth * 0.50

        rad =
            runoffWidth * 0.45

        inZone seg =
            let
                frac =
                    (seg.startDist + seg.len * 0.5) / max 1.0 totalLength
            in
            List.any (\( lo, hi ) -> frac >= lo && frac <= hi) cfg.sandZones

        toTrap seg ( curv, signedTurn ) =
            if inZone seg && curv > 0.04 then
                let
                    outSide =
                        if signedTurn >= 0 then
                            -1.0

                        else
                            1.0
                in
                Just
                    { x1 = seg.p0.x + seg.nx * outSide * offset
                    , y1 = seg.p0.y + seg.ny * outSide * offset
                    , x2 = seg.p1.x + seg.nx * outSide * offset
                    , y2 = seg.p1.y + seg.ny * outSide * offset
                    , radius = rad
                    }

            else
                Nothing
    in
    List.map2 toTrap segs curvs
        |> List.filterMap identity


sampleClosedCatmullRom : Int -> List Vec2 -> List Vec2
sampleClosedCatmullRom subs controls =
    let
        n =
            List.length controls

        getAt idx =
            let
                wrapped =
                    modBy n idx
            in
            controls
                |> List.drop wrapped
                |> List.head
                |> Maybe.withDefault { x = 0, y = 0 }

        sampleSpan i =
            let
                p0 =
                    getAt (i - 1)

                p1 =
                    getAt i

                p2 =
                    getAt (i + 1)

                p3 =
                    getAt (i + 2)
            in
            List.range 0 (subs - 1)
                |> List.map
                    (\k ->
                        catmullRom (toFloat k / toFloat subs) p0 p1 p2 p3
                    )
    in
    if n < 3 then
        controls

    else
        List.range 0 (n - 1)
            |> List.concatMap sampleSpan


catmullRom : Float -> Vec2 -> Vec2 -> Vec2 -> Vec2 -> Vec2
catmullRom t p0 p1 p2 p3 =
    let
        t2 =
            t * t

        t3 =
            t2 * t

        interp a b c d =
            0.5
                * ((2.0 * b)
                    + (-a + c) * t
                    + (2.0 * a - 5.0 * b + 4.0 * c - d) * t2
                    + (-a + 3.0 * b - 3.0 * c + d) * t3
                  )
    in
    { x = interp p0.x p1.x p2.x p3.x
    , y = interp p0.y p1.y p2.y p3.y
    }


buildSegments : List Vec2 -> List TrackSegment
buildSegments pts =
    case pts of
        [] ->
            []

        first :: rest ->
            let
                nextPts =
                    rest ++ [ first ]

                step idx p0 p1 ( distAcc, acc ) =
                    let
                        dx =
                            p1.x - p0.x

                        dy =
                            p1.y - p0.y

                        len =
                            max 0.001 (sqrt (dx * dx + dy * dy))

                        tx =
                            dx / len

                        ty =
                            dy / len
                    in
                    ( distAcc + len
                    , { index = idx
                      , p0 = p0
                      , p1 = p1
                      , dx = dx
                      , dy = dy
                      , len = len
                      , tx = tx
                      , ty = ty
                      , nx = -ty
                      , ny = tx
                      , startDist = distAcc
                      , hasCurb = False
                      , curvature = 0
                      , targetSpeedFactor = 1.0
                      }
                        :: acc
                    )

                loop idx ps1 ps2 state =
                    case ( ps1, ps2 ) of
                        ( a :: ra, b :: rb ) ->
                            loop (idx + 1) ra rb (step idx a b state)

                        _ ->
                            List.reverse (Tuple.second state)
            in
            loop 0 pts nextPts ( 0, [] )


computeCurvatures : List TrackSegment -> List ( Float, Float )
computeCurvatures segs =
    let
        n =
            List.length segs

        getSeg idx =
            segs
                |> List.drop (modBy n idx)
                |> List.head
    in
    if n < 3 then
        List.repeat n ( 0, 0 )

    else
        List.indexedMap
            (\i cur ->
                case ( getSeg (i - 1), getSeg (i + 1) ) of
                    ( Just prev, Just next ) ->
                        let
                            dot1 =
                                clamp -1 1 (prev.tx * cur.tx + prev.ty * cur.ty)

                            dot2 =
                                clamp -1 1 (cur.tx * next.tx + cur.ty * next.ty)

                            cross1 =
                                prev.tx * cur.ty - prev.ty * cur.tx

                            cross2 =
                                cur.tx * next.ty - cur.ty * next.tx
                        in
                        ( acos dot1 + acos dot2, cross1 + cross2 )

                    _ ->
                        ( 0, 0 )
            )
            segs


propagateBraking : Int -> List TrackSegment -> List TrackSegment
propagateBraking passes segs =
    if passes <= 0 then
        segs

    else
        case segs of
            [] ->
                []

            first :: _ ->
                let
                    shifted =
                        List.drop 1 segs ++ [ first ]

                    nextSegs =
                        List.map2
                            (\cur nxt ->
                                { cur
                                    | targetSpeedFactor =
                                        min cur.targetSpeedFactor (nxt.targetSpeedFactor + 0.085)
                                }
                            )
                            segs
                            shifted
                in
                propagateBraking (passes - 1) nextSegs


wrapDist : Float -> Float -> Float
wrapDist total d =
    if total <= 0 then
        0

    else
        let
            k =
                toFloat (floor (d / total))
        in
        d - k * total


{-| Find the nearest point, distance, direction, and surface for any world coordinate.
-}
queryTrack : Track -> Vec2 -> SurfaceQuery
queryTrack track pos =
    let
        defaultSeg =
            { index = 0
            , p0 = { x = 0, y = 0 }
            , p1 = { x = 1, y = 0 }
            , dx = 1
            , dy = 0
            , len = 1
            , tx = 1
            , ty = 0
            , nx = 0
            , ny = 1
            , startDist = 0
            , hasCurb = False
            , curvature = 0
            , targetSpeedFactor = 1.0
            }

        step seg best =
            let
                vx =
                    pos.x - seg.p0.x

                vy =
                    pos.y - seg.p0.y

                proj =
                    clamp 0 seg.len (vx * seg.tx + vy * seg.ty)

                cx =
                    seg.p0.x + seg.tx * proj

                cy =
                    seg.p0.y + seg.ty * proj

                rx =
                    pos.x - cx

                ry =
                    pos.y - cy

                distSq =
                    rx * rx + ry * ry
            in
            if distSq < best.distSq then
                { distSq = distSq
                , cx = cx
                , cy = cy
                , proj = proj
                , seg = seg
                }

            else
                best

        initBest =
            { distSq = 1.0e18
            , cx = 0
            , cy = 0
            , proj = 0
            , seg = defaultSeg
            }

        best =
            List.foldl step initBest track.segments

        dist =
            sqrt best.distSq

        toCenterX =
            best.cx - pos.x

        toCenterY =
            best.cy - pos.y

        normalToCenter =
            if dist > 0.0001 then
                { x = toCenterX / dist, y = toCenterY / dist }

            else
                { x = best.seg.nx, y = best.seg.ny }

        signedDist =
            (pos.x - best.cx) * best.seg.nx + (pos.y - best.cy) * best.seg.ny

        surf =
            if dist <= track.roadHalfWidth then
                Asphalt

            else if dist >= track.barrierDist then
                Barrier

            else if dist <= track.roadHalfWidth + track.curbWidth && best.seg.hasCurb then
                Curb

            else if isInSandTrap track.sandTraps pos then
                Sand

            else
                Grass
    in
    { surface = surf
    , dist = dist
    , signedDist = signedDist
    , closest = { x = best.cx, y = best.cy }
    , normalToCenter = normalToCenter
    , tangent = { x = best.seg.tx, y = best.seg.ty }
    , trackDist = best.seg.startDist + best.proj
    , segment = best.seg
    }


surfaceAt : Track -> Vec2 -> Surface
surfaceAt track pos =
    (queryTrack track pos).surface


isInSandTrap : List SandTrap -> Vec2 -> Bool
isInSandTrap traps pos =
    List.any (pointInCapsule pos) traps


pointInCapsule : Vec2 -> SandTrap -> Bool
pointInCapsule pos trap =
    let
        dx =
            trap.x2 - trap.x1

        dy =
            trap.y2 - trap.y1

        lenSq =
            dx * dx + dy * dy

        t =
            if lenSq < 0.0001 then
                0

            else
                clamp 0 1 (((pos.x - trap.x1) * dx + (pos.y - trap.y1) * dy) / lenSq)

        cx =
            trap.x1 + dx * t

        cy =
            trap.y1 + dy * t

        rx =
            pos.x - cx

        ry =
            pos.y - cy
    in
    rx * rx + ry * ry <= trap.radius * trap.radius


{-| Sample position, unit tangent, and right-hand unit normal at an arc-length
distance along the closed track centerline.
-}
pointAtDist : Track -> Float -> { pos : Vec2, tangent : Vec2, normal : Vec2, segment : TrackSegment }
pointAtDist track rawDist =
    let
        d =
            wrapDist track.totalLength rawDist

        fallback =
            case track.segments of
                s :: _ ->
                    { pos = s.p0
                    , tangent = { x = s.tx, y = s.ty }
                    , normal = { x = s.nx, y = s.ny }
                    , segment = s
                    }

                [] ->
                    { pos = { x = 0, y = 0 }
                    , tangent = { x = 1, y = 0 }
                    , normal = { x = 0, y = 1 }
                    , segment =
                        { index = 0
                        , p0 = { x = 0, y = 0 }
                        , p1 = { x = 1, y = 0 }
                        , dx = 1
                        , dy = 0
                        , len = 1
                        , tx = 1
                        , ty = 0
                        , nx = 0
                        , ny = 1
                        , startDist = 0
                        , hasCurb = False
                        , curvature = 0
                        , targetSpeedFactor = 1.0
                        }
                    }

        find segs =
            case segs of
                [] ->
                    fallback

                s :: rest ->
                    if d <= s.startDist + s.len || List.isEmpty rest then
                        let
                            local =
                                clamp 0 s.len (d - s.startDist)
                        in
                        { pos =
                            { x = s.p0.x + s.tx * local
                            , y = s.p0.y + s.ty * local
                            }
                        , tangent = { x = s.tx, y = s.ty }
                        , normal = { x = s.nx, y = s.ny }
                        , segment = s
                        }

                    else
                        find rest
    in
    find track.segments


{-| Staggered 2-wide F1/arcade starting grid placed cleanly behind the start/finish line.
Slot 0 is pole position; the player starts at the back or mid-pack for exciting overtaking!
-}
startingGrid : Track -> Int -> List { pos : Vec2, angle : Float, trackDist : Float }
startingGrid track count =
    let
        lateralOffset =
            min 18 (track.roadHalfWidth * 0.42)

        slotAt idx =
            let
                row =
                    idx // 2

                side =
                    if modBy 2 idx == 0 then
                        -1.0

                    else
                        1.0

                stagger =
                    if modBy 2 idx == 0 then
                        0.0

                    else
                        18.0

                backDist =
                    36.0 + toFloat row * 44.0 + stagger

                d =
                    wrapDist track.totalLength (track.totalLength - backDist)

                sample =
                    pointAtDist track d
            in
            { pos =
                { x = sample.pos.x + sample.normal.x * lateralOffset * side
                , y = sample.pos.y + sample.normal.y * lateralOffset * side
                }
            , angle = atan2 sample.tangent.y sample.tangent.x
            , trackDist = d
            }
    in
    List.range 0 (count - 1)
        |> List.map slotAt
