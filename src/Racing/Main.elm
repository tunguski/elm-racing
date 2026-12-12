module Racing.Main exposing (main)

{-| Web browser entry point (`Browser.element`).

Build a standalone playable HTML file with:

    elm make src/Racing/Main.elm --project=elm.json -o build/racing.html

-}

import Browser
import Browser.Events
import Json.Decode as Decode
import Racing.Game as Game
import Racing.Model exposing (Model, Msg(..), Screen(..))
import Racing.View as View


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( Game.init, Cmd.none )
        , update = \msg model -> ( Game.update msg model, Cmd.none )
        , view = View.view
        , subscriptions = subscriptions
        }


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ if model.screen == RaceScreen && not model.paused then
            Browser.Events.onAnimationFrameDelta Frame

          else
            Sub.none
        , Browser.Events.onKeyDown (Decode.map KeyDown (Decode.field "key" Decode.string))
        , Browser.Events.onKeyUp (Decode.map KeyUp (Decode.field "key" Decode.string))
        , Browser.Events.onVisibilityChange (\_ -> ReleaseAllKeys)
        ]
