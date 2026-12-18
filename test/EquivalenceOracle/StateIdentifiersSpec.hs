{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

module EquivalenceOracle.StateIdentifiersSpec (
    spec,
) where

import Utils

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Haal.BlackBox (Automaton (states, transitions), globalCharacterizingSet, localCharacterizingSet)
import Test.Hspec (Spec, describe, it)
import Test.QuickCheck (property)

spec :: Spec
spec = do
    describe "globalCharacterizingSet" $ do
        it "separates all states" $
            property $ \m@(Mealy aut) -> separatesAllStates m (globalCharacterizingSet aut)

    describe "localCharacterizingSet" $ do
        it "separates all other states" $
            property $ \m@(Mealy aut) -> all (\s -> separatesSingleState m (localCharacterizingSet aut s) s) (states aut)

        it "their union is a global characterizing set" $
            property $ \m@(Mealy aut) -> separatesAllStates m (foldMap (localCharacterizingSet aut) (states aut))


{- * Properties * -}

-- Assumes automaton is minimal
separatesAllStates :: (Foldable t) => Mealy Input Output -> t [Input] -> Bool
separatesAllStates (Mealy aut :: Mealy Input Output) wset =
    allDistinct2 (\s t -> any (\w -> walkFrom aut s w /= walkFrom aut t w) wset) (states aut)

-- Assumes automaton is minimal
separatesSingleState :: (Foldable t) => Mealy Input Output -> t [Input] -> Int -> Bool
separatesSingleState (Mealy aut :: Mealy Input Output) wpset s =
    all (\t -> if s == t then True else any (\w -> walkFrom aut s w /= walkFrom aut t w) wpset) (states aut)

{- * Helper functions * -}

-- Haal's interface doesn't allow to start from an arbitray state
walkFrom :: (Automaton aut s i o, _) => aut s i o -> s -> [i] -> [o]
walkFrom aut initial sequ = go initial sequ
  where
    go _ [] = []
    go s (i : is) = let (t, o) = (transitions aut) Map.! (s, i) in (o : go t is)

distinctPairs :: (Foldable t) => t a -> [(a, a)]
distinctPairs = d2 . toList
  where
    d2 [] = []
    d2 (a : as) = [(a, b) | b <- as] <> d2 as

allDistinct2 :: (Foldable t) => (a -> a -> Bool) -> t a -> Bool
allDistinct2 f = all (uncurry f) . distinctPairs
