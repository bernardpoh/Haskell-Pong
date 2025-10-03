import Graphics.Gloss.Data.Display
import Graphics.Gloss.Interface.Pure.Game

import Game

main :: IO ()
main = play
    (InWindow "Pong" (400, 300) (100, 100))
    black
    60
    initialWorld
    render
    handleEvent
    updateScene