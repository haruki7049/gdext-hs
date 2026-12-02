module Tetris.BagSpec (spec) where

import Data.List (sort)
import Test.Hspec
import Tetris.Bag
import Tetris.Piece (Kind, allKinds)

kindsOf :: Int -> Bag -> [Kind]
kindsOf 0 _ = []
kindsOf n b = let (k, b') = draw b in k : kindsOf (n - 1) b'

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks n xs = take n xs : chunks n (drop n xs)

spec :: Spec
spec = describe "7-bag" $ do
  it "gives every kind once in every seven pieces" $
    sequence_ [map sort (chunks 7 (kindsOf 700 (newBag seed))) `shouldBe` replicate 100 (sort allKinds) | seed <- [0, 1, 42, 123456789]]
  it "is the same for the same seed" $
    kindsOf 50 (newBag 7) `shouldBe` kindsOf 50 (newBag 7)
  it "differs for another seed" $
    kindsOf 50 (newBag 7) `shouldNotBe` kindsOf 50 (newBag 8)
  it "shows the next pieces without taking them" $ do
    let b = newBag 99
    peek 3 b `shouldBe` take 3 (kindsOf 3 b)
    peek 3 (snd (draw b)) `shouldBe` take 3 (drop 1 (kindsOf 4 b))
  it "always knows at least the next three pieces" $
    sequence_ [length (peek 3 b) `shouldBe` 3 | b <- take 30 (iterate (snd . draw) (newBag 5))]
  it "does not put the same kind first every time" $
    length (filter id [fst (draw (newBag s)) /= fst (draw (newBag 0)) | s <- [1 .. 40]]) `shouldSatisfy` (> 10)
