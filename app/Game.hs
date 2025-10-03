{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell #-}

module Game where

import Control.Lens
import Graphics.Gloss.Data.Picture
import Graphics.Gloss.Interface.Pure.Game
import Linear.V2
import Linear.Vector
import Linear.Metric

data World = World {
    _ball :: Ball
,   _paddle1 :: Paddle
,   _paddle2 :: Paddle
,   _scorecounter :: ScoreCounter
,   _verticaldivider :: VerticalDivider
,   _ballWaiting :: Float
}

data Paddle = Paddle {
    _paddlePosition :: V2 Float
,   _paddleVelocity :: V2 Float
,   _targetVelocity :: V2 Float
,   _width :: Float
,   _height :: Float
}

data Ball = Ball {
    _ballPosition :: V2 Float
,   _ballVelocity :: V2 Float
,   _radius :: Float
}

data ScoreCounter = ScoreCounter {
    _score :: (Int,Int)
}

data VerticalDivider = VerticalDivider

makeLenses ''World
makeLenses ''Paddle
makeLenses ''Ball
makeLenses ''ScoreCounter

class HasPosition a where
    position :: Lens' a (V2 Float)
    velocity :: Lens' a (V2 Float)
instance HasPosition Paddle where
    position = paddlePosition
    velocity = paddleVelocity
instance HasPosition Ball where
    position = ballPosition
    velocity = ballVelocity

class Scene a where
    render::a -> Picture
    handleEvent::Event-> a -> a
    updateScene::Float -> a -> a
    render = const Blank
    handleEvent = const id
    updateScene = const id

instance Scene Paddle where
    render p = translate x y $ color white
        $ rectangleSolid w h <> translate 0 h1 (circleSolid w1) <> translate 0 (-h1) (circleSolid w1)
        where
            V2 x y = p^.position
            (w,h) = (p^.width, p^.height)
            (w1, h1) = (w/2, h/2)

instance Scene Ball where
    render b = translate (b^.position._x) (b^.position._y) $ color white $ circleSolid (b^.radius)

instance Scene ScoreCounter where
    render s = counter1 <> counter2
        where
            shownumber n
                | n < 10 = "0" ++ show n
                | otherwise = show n
            counter1 = scale 0.5 0.5 $ translate (-220) 0 $ color white $ Text (shownumber $ s^.score._1)
            counter2 = scale 0.5 0.5 $ translate (50) 0 $ color white $ Text (shownumber $ s^.score._2)

instance Scene VerticalDivider where
    render _ = mconcat [translate (-1) (y*10) $ color white $ rectangleSolid 2 5 | y <- [-15..15]]

initialWorld::World
initialWorld = World initialBall initialPaddle1 initialPaddle2 intialScore VerticalDivider 0
    where
        initialBall = Ball zero (V2 300 0) 5
        initialPaddle1 = Paddle (V2 (-160) 0) zero zero 6 40
        initialPaddle2 = Paddle (V2 (160) 0) zero zero 6 40
        intialScore = ScoreCounter (0,0)

instance Scene World where
    handleEvent event = case event of
        EventKey (SpecialKey KeyUp) Down _ _ -> paddle1.targetVelocity._y .~ 200
        EventKey (SpecialKey KeyUp) Up _ _ -> paddle1.targetVelocity._y .~ 0
        EventKey (SpecialKey KeyDown) Down _ _ -> paddle1.targetVelocity._y .~ (-200)
        EventKey (SpecialKey KeyDown) Up _ _ -> paddle1.targetVelocity._y .~ 0
        EventKey (Char 'w') Down _ _ -> paddle2.targetVelocity._y .~ 200
        EventKey (Char 'w') Up _ _ -> paddle2.targetVelocity._y .~ 0
        EventKey (Char 's') Down _ _ -> paddle2.targetVelocity._y .~ (-200)
        EventKey (Char 's') Up _ _ -> paddle2.targetVelocity._y .~ 0
        _ -> id
    updateScene dt w = w
        & ball.position +~ w^.ball.velocity ^* dt
        & paddle1 %~ updatePaddle 
        & paddle2 %~ updatePaddle
        & ball %~ wallBounce
        & ball %~ paddleBounce (w^.paddle1) . paddleBounce (w^.paddle2)
        & edgeCollision (w^.ball)
        & ballWaiting -~ dt
        & ballWaiting %~ max 0
        & if w^.ballWaiting > 0 then ball .~ w^.ball else id
        where
            updatePaddle p = p
                & velocity .~ lerp (dt*24) (p^.velocity) (p^.targetVelocity)
                & position +~ p^.velocity ^* dt
                & position._y %~ min (150-p^.height/2) . max (p^.height/2-150)
            wallBounce b = case b^.position of
                V2 _ y | abs y > 150-b^.radius -> b & velocity._y %~ abs & velocity._y *~ negate (signum y)
                _ -> b
            paddleBounce p b
                | abs (b^.position._x - p^.position._x) < p^.width 
                && abs (b^.position._y - p^.position._y) < p^.height
                    = b & velocity .~ norm (b^.velocity) *^ normalize (b^.velocity & _x %~ negate & _y .~ ((b^.position._y-p^.position._y)/p^.height) * 2 * abs (b^.velocity._x))
                | otherwise = b
            edgeCollision b
                | b^.position._x > 200-b^.radius = (scorecounter.score._1 +~ 1) . resetBall (negate $ b^.position)
                | b^.position._x < b^.radius-200 = (scorecounter.score._2 +~ 1) . resetBall (negate $ b^.position)
                | otherwise = id
            resetBall direction = (ball.position .~ zero) . (ball.velocity .~ normalize direction ^* 300) . (ballWaiting .~ 0.4)
    
    render w = render (w^.ball) <> render (w^.paddle1) <> render (w^.paddle2) <> render (w^.scorecounter) <> render (w^.verticaldivider)
