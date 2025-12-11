module Main where

import Graphics.Gloss
    ( white,
      rectangleSolid,
      animate,
      makeColorI,
      Display(InWindow),
      Color,
      Picture(Color, Pictures, Translate) )
import Graphics.Gloss.Interface.Environment (getScreenSize)
import System.Random (randomRs, getStdGen, StdGen)

snowColor :: Color
snowColor = white
skyColor :: Color
skyColor = makeColorI 47 13 104 255

defaultScreenSize :: (Int, Int)
defaultScreenSize = (800, 600)

main :: IO ()
main = do
    (x, y) <- getScreenSize
    gen <- getStdGen
    animate
        (InWindow "Snowfall" defaultScreenSize (100, 100))
        skyColor
        (frame x y gen)

frame :: Int -> Int -> StdGen -> Float -> Picture
frame x y gen time = 
    Pictures 
        [movingSnowflake time (xi - (x `quot` 2)) y offset |
            (xi, offset) <- zip xs upperOffsets ++ zip xs lowerOffsets]
    where snowflakeSpacing = round snowflakeSide * 2
          xs = [0, snowflakeSpacing .. x]
          upperOffsets = randomRs (-(y `quot` 2), 0) gen
          lowerOffsets = randomRs (0, y `quot` 2) gen

movingSnowflake :: Float -> Int -> Int -> Int -> Picture
movingSnowflake time x y offset = 
    Translate 
        (fromIntegral x) 
        (snowflakeY time y offset)
        snowflake

snowflakeY :: Float -> Int -> Int -> Float
snowflakeY time y offset
    | pos > -fromIntegral (y `quot` 2) = pos
    | otherwise = pos + fromIntegral y
    where pos = fromIntegral (-(floor (time * snowSpeed) `mod` y) + offset) :: Float

snowSpeed :: Float
snowSpeed = 150

snowflakeSide :: Float
snowflakeSide = 20

snowflake :: Picture
snowflake = Color snowColor $ rectangleSolid snowflakeSide snowflakeSide