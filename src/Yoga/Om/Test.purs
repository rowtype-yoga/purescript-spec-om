module Yoga.Om.Test
  ( describe
  , it
  , itWith
  , testOm
  , fail
  , shouldEqual
  , shouldNotEqual
  , shouldSatisfy
  , shouldNotSatisfy
  , shouldContain
  , shouldNotContain
  , textContentShouldEqual
  , module Spec
  ) where

import Prelude

import Data.Foldable (class Foldable, elem, notElem)
import Data.Identity (Identity)
import Effect.Aff (Aff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception as Exception
import Web.DOM.Node (textContent)
import Web.HTML.HTMLElement (HTMLElement)
import Web.HTML.HTMLElement as HTMLElement
import Test.Spec (Spec, SpecT, after_, before_, beforeAll_, afterAll_, pending, focus, parallel, sequential) as Spec
import Test.Spec as FullSpec
import Yoga.Om (Om)
import Yoga.Om as Om

type SpecOm ctx a = Spec.SpecT Aff ctx Identity a

testOm :: forall ctx a. Monoid a => ctx -> Om ctx () a -> Aff a
testOm ctx = Om.runOm ctx { exception: mempty }

describe :: forall ctx. String -> Aff ctx -> SpecOm ctx Unit -> Spec.Spec Unit
describe name mkCtx body = FullSpec.describe name do
  FullSpec.before mkCtx body

it :: forall ctx. String -> Om ctx () Unit -> SpecOm ctx Unit
it name om = FullSpec.it name \ctx ->
  Om.runOm ctx { exception: mempty } om

itWith :: forall ctx ctx'. String -> Aff ctx' -> Om ctx' () Unit -> SpecOm ctx Unit
itWith name mkCtx om = FullSpec.it name \_ -> do
  ctx' <- mkCtx
  Om.runOm ctx' { exception: mempty } om

fail :: forall m. MonadEffect m => String -> m Unit
fail = liftEffect <<< Exception.throwException <<< Exception.error

shouldEqual :: forall m t. MonadEffect m => Show t => Eq t => t -> t -> m Unit
shouldEqual v1 v2 = when (v1 /= v2) $ fail $ show v1 <> " ≠ " <> show v2

shouldNotEqual :: forall m t. MonadEffect m => Show t => Eq t => t -> t -> m Unit
shouldNotEqual v1 v2 = when (v1 == v2) $ fail $ show v1 <> " = " <> show v2

shouldSatisfy :: forall m t. MonadEffect m => Show t => t -> (t -> Boolean) -> m Unit
shouldSatisfy v pred = unless (pred v) $ fail $ show v <> " does not satisfy predicate"

shouldNotSatisfy :: forall m t. MonadEffect m => Show t => t -> (t -> Boolean) -> m Unit
shouldNotSatisfy v pred = when (pred v) $ fail $ show v <> " satisfies predicate"

shouldContain :: forall m f a. MonadEffect m => Show a => Eq a => Show (f a) => Foldable f => f a -> a -> m Unit
shouldContain c e = when (e `notElem` c) $ fail $ show e <> " ∉ " <> show c

shouldNotContain :: forall m f a. MonadEffect m => Show a => Eq a => Show (f a) => Foldable f => f a -> a -> m Unit
shouldNotContain c e = when (e `elem` c) $ fail $ show e <> " ∈ " <> show c

textContentShouldEqual :: forall m. MonadEffect m => HTMLElement -> String -> m Unit
textContentShouldEqual elem str = do
  content <- liftEffect $ textContent (HTMLElement.toNode elem)
  content `shouldEqual` str
