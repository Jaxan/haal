{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

module EquivalenceOracle.StateIdentifiersSpec (
    spec,
) where

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Test.Hspec (Spec, describe, it)
import Test.QuickCheck (property)

import Haal.BlackBox (Automaton (states, transitions), globalCharacterizingSet, localCharacterizingSet)
import Haal.EquivalenceOracle.HSIMethod (splittingTreeMealy, stateIdentifierFor)
import Utils

spec :: Spec
spec = do
    describe "globalCharacterizingSet" $ do
        it "separates all states" $
            property $ \m@(Mealy aut) ->
                separatesAllStates m (globalCharacterizingSet aut)

    describe "localCharacterizingSet" $ do
        it "separates all other states" $
            property $ \m@(Mealy aut) ->
                all (\s -> separatesSingleState m (localCharacterizingSet aut s) s) (states aut)

        it "their union is a global characterizing set" $
            property $ \m@(Mealy aut) ->
                separatesAllStates m (foldMap (localCharacterizingSet aut) (states aut))

    describe "splittingTreeMealy" $ do
        it "separates all other states" $
            property $ \m@(Mealy aut) ->
                let (p, st) = splittingTreeMealy aut
                 in all (\s -> separatesSingleState m (stateIdentifierFor p st s) s) (states aut)

        it "their union is a global characterizing set" $
            property $ \m@(Mealy aut) ->
                let (p, st) = splittingTreeMealy aut
                 in separatesAllStates m (foldMap (Set.fromList . stateIdentifierFor p st) (states aut))

        it "the sequences are harmonised" $
            property $ \m@(Mealy aut) ->
                let (p, st) = splittingTreeMealy aut
                 in harmonised m (stateIdentifierFor p st)

-- * Properties *

-- Assumes automaton is minimal
separatesAllStates :: (Foldable t) => Mealy Input Output -> t [Input] -> Bool
separatesAllStates (Mealy aut) wset =
    allDistinct2 (\s t -> any (\w -> walkFrom aut s w /= walkFrom aut t w) wset) (states aut)

-- Assumes automaton is minimal
separatesSingleState :: (Foldable t) => Mealy Input Output -> t [Input] -> Int -> Bool
separatesSingleState (Mealy aut) wpset s =
    all (\t -> if s == t then True else any (\w -> walkFrom aut s w /= walkFrom aut t w) wpset) (states aut)

harmonised :: Mealy Input Output -> (Int -> [[Input]]) -> Bool
harmonised (Mealy aut) hsi =
    allDistinct2 (\s t -> any (\w -> walkFrom aut s w /= walkFrom aut t w) (intersectAt s t)) (states aut)
  where
    -- TODO: When I remove the redundant prefixes, the intersection will be
    -- harder to compute. But now this is exactly what we need.
    intersectAt s t = Set.intersection (Set.fromList (hsi s)) (Set.fromList (hsi t))

-- * Helper functions *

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
