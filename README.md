# elm-racing — Retro 2D Top-Down Racing Game

**▶ Play it live: <https://tunguski.github.io/elm-racing/>**

A retro top-down 2D arcade-sim racing game built in [elm-lang](https://github.com/tunguski/elm-lang),
inspired by *Ultimate Racing 2D 2*. Designed with a clean split between the **pure simulation core**
(compilable to portable `.elmbc` bytecode for future Android ART execution) and the **retro SVG web frontend**.

## Features

- **Single Race Mode** — choose your track, vehicle, 4-part upgrades, race laps, and AI opponent count.
- **3 Distinct Vehicles**:
  - **Kart 125** — lightweight, razor-sharp steering, agile in tight hairpins, gets pushed more in contact.
  - **GT Coupe** — heavier, planted touring coupe with progressive drift and strong mid-range torque.
  - **Formula V8** — highest top speed & downforce grip on asphalt; heavily punished off-track.
- **4 Upgradeable Parts × 5 Levels Each** (`Stock` → `Stage 5`):
  - **Engine** — increases engine thrust and top speed.
  - **Tires** — increases lateral/braking grip and off-track recovery.
  - **Brakes** — increases stopping power and brake stability.
  - **Aero & Susp** — improves steering turn-in, high-speed downforce, aero efficiency, and curb/bump stability.
- **3 Asphalt Circuits with Distinct Roadside Surfaces**:
  - **Sunset Speedway** (Fast tri-oval with deep outer sand traps)
  - **Apex GP** (Balanced Grand Prix circuit with heavy-braking hairpins and S-curves)
  - **Canyon Hairpins** (Tight technical club track with close barriers)
- **Physics & Collisions**:
  - Forward/lateral velocity decomposition with progressive sustained-turn traction loss (friction circle, `tireLoad` buildup, Pacejka-style kinetic slide drop-off, scaled by vehicle class and upgrades) and live HUD `GRIP` indicator.
  - Distinct surface models: **Asphalt**, **Curb** (equal-length red/white kerbs with rumble + slight grip drop), **Grass** (slippery + high drag), **Sand** (heavy drag + weak traction), and **Barrier** (Armco guardrails + corner tire-wall stacks).
  - Dual-circle hull **barrier collisions** (bounce, wall-scrape slowdown, rotational deflection, sparks).
  - Dual-circle **car-to-car collisions** with mass-weighted momentum transfer and spin impulse.
  - GPU-composited multi-layer Follow Cam (`translate3d` + `Html.Lazy` caching) targeting smooth 60 FPS, plus keyboard and optional on-screen **Touch Controls**.

## Controls

| Key | Action |
|---|---|
| `W` / `↑` | Accelerate |
| `S` / `↓` | Brake / Reverse |
| `A` `D` / `←` `→` | Steer |
| `Space` | Handbrake Drift |
| `C` | Toggle Camera (Follow / Full Track) |
| `P` | Pause |
| `R` | Restart Race |
| `Esc` | Back to Garage |

## Architecture (Android-Ready Core)

| Module | File | Role |
|---|---|---|
| `Racing.Model` | [src/Racing/Model.elm](src/Racing/Model.elm) | Pure types: vehicles, upgrades, surfaces, tracks, cars, inputs, game state. |
| `Racing.Vehicle` | [src/Racing/Vehicle.elm](src/Racing/Vehicle.elm) | 3 vehicle classes and 4×5 upgrade scaling + stat ratings. |
| `Racing.Track` | [src/Racing/Track.elm](src/Racing/Track.elm) | 3 Catmull-Rom circuits, exact distance-field `surfaceAt`, curved sand traps, starting grid. |
| `Racing.Physics` | [src/Racing/Physics.elm](src/Racing/Physics.elm) | 2D slip-angle vehicle dynamics, surface drag/grip, barrier & car-to-car collisions, laps. |
| `Racing.Ai` | [src/Racing/Ai.elm](src/Racing/Ai.elm) | Pure lookahead racing AI with corner braking and overtaking avoidance. |
| `Racing.Game` | [src/Racing/Game.elm](src/Racing/Game.elm) | Fixed-timestep (60 Hz) race loop, countdown, camera tracking, standings. |
| `Racing.View` | [src/Racing/View.elm](src/Racing/View.elm) | Web-only retro SVG viewport, garage UI, HUD, minimap, and touch controls. |
| `Racing.Main` | [src/Racing/Main.elm](src/Racing/Main.elm) | Web-only `Browser.element` entry point (`onAnimationFrameDelta`, keyboard). |

Everything except `Racing.View` and `Racing.Main` has **zero browser/DOM imports** and compiles
directly to `.elmbc` bytecode for the pure-Java VM (runnable on Android's ART alongside a native
Android Canvas/SurfaceView renderer).

## Build, Test & Run

From the `elm-lang` repository root (using `java -jar target/elm.jar` or `./elm.sh`):

```sh
# 1. Build standalone browser HTML game
./elm.sh make projects/elm-racing/src/Racing/Main.elm --project=projects/elm-racing/elm.json -o projects/elm-racing/build/racing.html

# 2. Run unit & physics test suite
./elm.sh test projects/elm-racing/test/RacingTest.elm \
  projects/elm-racing/src/Racing/Model.elm \
  projects/elm-racing/src/Racing/Vehicle.elm \
  projects/elm-racing/src/Racing/Track.elm \
  projects/elm-racing/src/Racing/Physics.elm \
  projects/elm-racing/src/Racing/Ai.elm \
  projects/elm-racing/src/Racing/Game.elm

# 3. Compile pure core engine to portable .elmbc bytecode (Android ART ready)
./elm.sh bytecode \
  projects/elm-racing/src/Racing/Game.elm \
  projects/elm-racing/src/Racing/Model.elm \
  projects/elm-racing/src/Racing/Vehicle.elm \
  projects/elm-racing/src/Racing/Track.elm \
  projects/elm-racing/src/Racing/Physics.elm \
  projects/elm-racing/src/Racing/Ai.elm \
  -o projects/elm-racing/build/racing-core.elmbc
```
