module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)
import Effect.Random (random, randomBool, randomInt, randomRange)
import Test.Assert (assert, assertEqual)

repeatCheck :: Int -> Effect Unit -> Effect Unit
repeatCheck n action
  | n <= 0 = pure unit
  | otherwise = do
      action
      repeatCheck (n - 1) action

checkRandomDistinct :: Int -> Number -> Effect Boolean
checkRandomDistinct n first
  | n <= 0 = pure false
  | otherwise = do
      v <- random
      assert $ v >= 0.0 && v < 1.0
      if v /= first then pure true
      else checkRandomDistinct (n - 1) first

checkBools :: Int -> Boolean -> Boolean -> Effect { sawTrue :: Boolean, sawFalse :: Boolean }
checkBools n sawTrue sawFalse
  | n <= 0 || (sawTrue && sawFalse) = pure { sawTrue, sawFalse }
  | otherwise = do
      b <- randomBool
      checkBools (n - 1) (sawTrue || b) (sawFalse || not b)

main :: Effect Unit
main = do
  log "Testing random in [0, 1) and fresh draws..."
  first <- random
  assert $ first >= 0.0 && first < 1.0
  sawDistinct <- checkRandomDistinct 200 first
  assert sawDistinct

  log "Testing randomInt single-value ranges..."
  repeatCheck 20 do
    v <- randomInt 7 7
    assertEqual { expected: 7, actual: v }
  repeatCheck 20 do
    v <- randomInt (-3) (-3)
    assertEqual { expected: (-3), actual: v }
  repeatCheck 20 do
    v <- randomInt 0 0
    assertEqual { expected: 0, actual: v }

  log "Testing randomInt normal, negative, spanning-zero, and swapped ranges..."
  repeatCheck 200 do
    i <- randomInt 1 10
    assert $ i >= 1 && i <= 10
  repeatCheck 200 do
    i <- randomInt (-10) (-1)
    assert $ i >= (-10) && i <= (-1)
  repeatCheck 200 do
    i <- randomInt (-5) 5
    assert $ i >= (-5) && i <= 5
  repeatCheck 100 do
    i <- randomInt 10 1
    assert $ i >= 1 && i <= 10
  repeatCheck 20 do
    i <- randomInt 5 4
    assert $ i >= 4 && i <= 5

  log "Testing randomRange in [min, max)..."
  repeatCheck 200 do
    r <- randomRange 1.0 10.0
    assert $ r >= 1.0 && r < 10.0
  repeatCheck 200 do
    r <- randomRange (-10.0) (-1.0)
    assert $ r >= (-10.0) && r < (-1.0)
  repeatCheck 200 do
    r <- randomRange (-2.5) 2.5
    assert $ r >= (-2.5) && r < 2.5
  exact <- randomRange 3.5 3.5
  assertEqual { expected: 3.5, actual: exact }

  log "Testing randomBool produces both true and false..."
  bools <- checkBools 128 false false
  assert bools.sawTrue
  assert bools.sawFalse

  log "All tests passed!"
