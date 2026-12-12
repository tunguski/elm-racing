module Racing.Model exposing
    ( AiProfile
    , CameraMode(..)
    , Car
    , ControlInput
    , Difficulty(..)
    , DriverKind(..)
    , KeyState
    , Model
    , Msg(..)
    , PartId(..)
    , Particle
    , RacePhase(..)
    , SandTrap
    , SceneryItem(..)
    , Screen(..)
    , SkidMark
    , Surface(..)
    , SurfaceProps
    , Track
    , TrackId(..)
    , TrackSegment
    , Upgrades
    , Vec2
    , VehicleId(..)
    , VehicleSpec
    , allDifficulties
    , allParts
    , allTracks
    , allVehicles
    , difficultyName
    , emptyKeyState
    , maxUpgradeLevel
    , neutralInput
    , opponentCount
    , partDescription
    , partName
    , stockUpgrades
    , surfaceName
    , trackName
    , vehicleName
    )

{-| Pure data types for the 2D top-down racing engine.

This module intentionally has zero browser/DOM dependencies so that the core
simulation can compile both to JavaScript (web playable build) and to portable
`.elmbc` bytecode (for future Android ART execution).

-}


type alias Vec2 =
    { x : Float
    , y : Float
    }


type VehicleId
    = Kart125
    | RallyTurbo
    | GtCoupe
    | MuscleV8
    | FormulaV8
    | LmpProto


allVehicles : List VehicleId
allVehicles =
    [ Kart125, RallyTurbo, GtCoupe, MuscleV8, FormulaV8, LmpProto ]


vehicleName : VehicleId -> String
vehicleName vid =
    case vid of
        Kart125 ->
            "Kart 125"

        RallyTurbo ->
            "Rally Turbo"

        GtCoupe ->
            "GT Coupe"

        MuscleV8 ->
            "Muscle V8"

        FormulaV8 ->
            "Formula V8"

        LmpProto ->
            "LMP Proto"


type PartId
    = Engine
    | Tires
    | Brakes
    | Aero


allParts : List PartId
allParts =
    [ Engine, Tires, Brakes, Aero ]


partName : PartId -> String
partName part =
    case part of
        Engine ->
            "Engine"

        Tires ->
            "Tires"

        Brakes ->
            "Brakes"

        Aero ->
            "Aero & Susp"


partDescription : PartId -> String
partDescription part =
    case part of
        Engine ->
            "Power & top speed"

        Tires ->
            "Corner & traction grip"

        Brakes ->
            "Stopping force & control"

        Aero ->
            "Turn-in, downforce & stability"


{-| 0 = Stock, 1..5 = 5 upgrade tiers per part.
-}
maxUpgradeLevel : Int
maxUpgradeLevel =
    5


type alias Upgrades =
    { engine : Int
    , tires : Int
    , brakes : Int
    , aero : Int
    }


stockUpgrades : Upgrades
stockUpgrades =
    { engine = 0
    , tires = 0
    , brakes = 0
    , aero = 0
    }


{-| Effective physical characteristics of a vehicle after upgrades are applied.
All units are in world-pixels and seconds (approx 10 px = 1 meter).
-}
type alias VehicleSpec =
    { vehicleId : VehicleId
    , name : String
    , tagline : String
    , mass : Float
    , inertia : Float
    , engineForce : Float
    , maxSpeed : Float
    , reverseSpeed : Float
    , brakeForce : Float
    , lateralGrip : Float
    , handbrakeGrip : Float
    , tractionBuildRate : Float
    , tractionRecovery : Float
    , slideGripRatio : Float
    , throttleOversteer : Float
    , steerRate : Float
    , speedSteerFactor : Float
    , downforceGrip : Float
    , aeroDrag : Float
    , curbStability : Float
    , offTrackPenalty : Float
    , length : Float
    , width : Float
    , hullOffset : Float
    , hullRadius : Float
    , restitution : Float
    }


type Surface
    = Asphalt
    | Curb
    | Grass
    | Sand
    | Barrier


surfaceName : Surface -> String
surfaceName surf =
    case surf of
        Asphalt ->
            "ASPHALT"

        Curb ->
            "CURB"

        Grass ->
            "GRASS"

        Sand ->
            "SAND"

        Barrier ->
            "BARRIER"


type alias SurfaceProps =
    { grip : Float
    , rollingDrag : Float
    , traction : Float
    , curbJitter : Float
    , skidColor : String
    }


type TrackId
    = SunsetSpeedway
    | ApexCircuit
    | CanyonClub
    | MonzaTemple
    | SuzukaEsses
    | HarborStreet


allTracks : List TrackId
allTracks =
    [ SunsetSpeedway, ApexCircuit, CanyonClub, MonzaTemple, SuzukaEsses, HarborStreet ]


trackName : TrackId -> String
trackName tid =
    case tid of
        SunsetSpeedway ->
            "Sunset Speedway"

        ApexCircuit ->
            "Apex GP"

        CanyonClub ->
            "Canyon Hairpins"

        MonzaTemple ->
            "Monza Temple"

        SuzukaEsses ->
            "Suzuka Figure-S"

        HarborStreet ->
            "Harbor Street GP"


type alias TrackSegment =
    { index : Int
    , p0 : Vec2
    , p1 : Vec2
    , dx : Float
    , dy : Float
    , len : Float
    , tx : Float
    , ty : Float
    , nx : Float
    , ny : Float
    , startDist : Float
    , hasCurb : Bool
    , curvature : Float
    , targetSpeedFactor : Float
    }


type alias SandTrap =
    { x1 : Float
    , y1 : Float
    , x2 : Float
    , y2 : Float
    , radius : Float
    }


type SceneryItem
    = Tribune { pos : Vec2, angle : Float, width : Float, awningColor : String }
    | ParkingLot { pos : Vec2, angle : Float, rows : Int, cols : Int }
    | FoodTruck { pos : Vec2, angle : Float, color : String, stripeColor : String }
    | AdBanner { pos : Vec2, angle : Float, width : Float, bgColor : String, accentColor : String, label : String }
    | PaddockTent { pos : Vec2, angle : Float, color : String }
    | MarshalPost { pos : Vec2, angle : Float }


type alias Track =
    { id : TrackId
    , name : String
    , subtitle : String
    , difficulty : String
    , roadHalfWidth : Float
    , curbWidth : Float
    , barrierDist : Float
    , segments : List TrackSegment
    , totalLength : Float
    , sandTraps : List SandTrap
    , boundsMinX : Float
    , boundsMinY : Float
    , boundsMaxX : Float
    , boundsMaxY : Float
    , decorTrees : List { pos : Vec2, size : Float, kind : Int }
    , tireWalls : List { pos : Vec2, isRed : Bool }
    , grandstand : { pos : Vec2, angle : Float, width : Float }
    , pitBuilding : { pos : Vec2, angle : Float, width : Float }
    , scenery : List SceneryItem
    }


type alias ControlInput =
    { throttle : Float
    , brake : Float
    , steer : Float
    , handbrake : Bool
    }


neutralInput : ControlInput
neutralInput =
    { throttle = 0
    , brake = 0
    , steer = 0
    , handbrake = False
    }


type Difficulty
    = Easy
    | Medium
    | Hard


allDifficulties : List Difficulty
allDifficulties =
    [ Easy, Medium, Hard ]


difficultyName : Difficulty -> String
difficultyName diff =
    case diff of
        Easy ->
            "Easy"

        Medium ->
            "Medium"

        Hard ->
            "Hard"


{-| Always race against 7 AI opponents (8 cars total on the grid).
-}
opponentCount : Int
opponentCount =
    7


type alias AiProfile =
    { skill : Float
    , aggression : Float
    , lineOffset : Float
    , difficulty : Difficulty
    }


type DriverKind
    = Human
    | AiDriver AiProfile


type alias Car =
    { id : Int
    , name : String
    , color : String
    , accentColor : String
    , vehicleId : VehicleId
    , upgrades : Upgrades
    , spec : VehicleSpec
    , driver : DriverKind
    , pos : Vec2
    , vel : Vec2
    , angle : Float
    , angVel : Float
    , steerAngle : Float
    , surface : Surface
    , slipRatio : Float
    , tireLoad : Float
    , speed : Float
    , braking : Bool
    , throttling : Bool
    , lap : Int
    , checkpoint : Int
    , trackDist : Float
    , totalProgress : Float
    , currentLapTime : Float
    , bestLapTime : Maybe Float
    , finishTime : Maybe Float
    , finished : Bool
    , collisionsCount : Int
    , impactFlash : Float
    }


type alias SkidMark =
    { x1 : Float
    , y1 : Float
    , x2 : Float
    , y2 : Float
    , color : String
    , age : Float
    }


type alias Particle =
    { x : Float
    , y : Float
    , vx : Float
    , vy : Float
    , color : String
    , radius : Float
    , life : Float
    , maxLife : Float
    }


type CameraMode
    = FollowCam
    | OverviewCam


type Screen
    = SetupScreen
    | RaceScreen


type RacePhase
    = Countdown Float
    | Racing
    | Finished


type alias KeyState =
    { up : Bool
    , down : Bool
    , left : Bool
    , right : Bool
    , handbrake : Bool
    }


emptyKeyState : KeyState
emptyKeyState =
    { up = False
    , down = False
    , left = False
    , right = False
    , handbrake = False
    }


type alias Model =
    { screen : Screen
    , selectedTrack : TrackId
    , selectedVehicle : VehicleId
    , upgrades : Upgrades
    , totalLaps : Int
    , difficulty : Difficulty
    , track : Track
    , phase : RacePhase
    , raceTime : Float
    , paused : Bool
    , cameraMode : CameraMode
    , cameraPos : Vec2
    , showTouchControls : Bool
    , keys : KeyState
    , cars : List Car
    , skidMarks : List SkidMark
    , particles : List Particle
    , accumulator : Float
    , smoothDt : Float
    , fps : Int
    , stepCount : Int
    }


type Msg
    = SelectTrack TrackId
    | SelectVehicle VehicleId
    | SetUpgrade PartId Int
    | StepUpgrade PartId Int
    | ApplyUpgradePreset Upgrades
    | SetLaps Int
    | SetDifficulty Difficulty
    | StartRace
    | RestartRace
    | BackToSetup
    | TogglePause
    | ToggleCamera
    | ToggleTouchControls
    | Frame Float
    | KeyDown String
    | KeyUp String
    | TouchControl String Bool
    | ReleaseAllKeys
