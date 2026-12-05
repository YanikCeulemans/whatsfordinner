module Common.Test.GroceryList (spec) where

import Prelude

import Common.Amount as Amount
import Common.Extensions.ULID as ULIDE
import Common.GroceryEntryId (GroceryEntryId)
import Common.GroceryList (GroceryList)
import Common.GroceryList as GroceryList
import Common.GroceryListId (GroceryListId)
import Common.Id (Id)
import Common.Id as Id
import Data.Array ((!!), (..))
import Data.Array as Array
import Data.Either as Either
import Data.Maybe (Maybe(..))
import Data.Maybe as Maybe
import Data.Traversable (for)
import Data.Tuple (Tuple(..), snd)
import Effect.Class (class MonadEffect, liftEffect)
import Partial.Unsafe (unsafeCrashWith)
import Simple.ULID as ULID
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

rawGroceryListId :: String
rawGroceryListId = "01KYT1C1V8PFXTV7NH74VKSF4K"

groceryListId :: GroceryListId
groceryListId = Id.MkId
  $ Either.fromRight' crash
  $ ULIDE.parse rawGroceryListId
  where
  crash _ = unsafeCrashWith "invalid hardcoded ulid"

emptyGroceryList :: GroceryList
emptyGroceryList = GroceryList.createEmpty groceryListId

genIds :: forall a m. MonadEffect m => Int -> Int -> m (Array (Id a))
genIds from to = liftEffect $ for (from .. to) genId
  where
  genId _ = Id.MkId <$> ULID.genULID ULIDE.prng

groceryListWith
  :: forall r m
   . Functor m
  => MonadEffect m
  => { groceriesAmount :: Int | r }
  -> m GroceryList
groceryListWith { groceriesAmount }
  | groceriesAmount < 1 = unsafeCrashWith
      "groceries amount must be greater than 0"
  | otherwise =
      genIds 0 (groceriesAmount - 1)
        <#> Array.mapWithIndex Tuple
          >>> Array.foldl upsertGrocery emptyGroceryList
      where
      upsertGrocery groceryList (Tuple index id) =
        snd $ GroceryList.upsertGrocery'
          (Just index)
          id
          ("grocery " <> show index)
          (Amount.unitless 1.0)
          groceryList

moveGrocerySpec :: Spec Unit
moveGrocerySpec =
  describe "move grocery" do
    it "move grocery infrontOf works" do
      sut <- groceryListWith { groceriesAmount: 6 }
      let
        groceries = GroceryList.sortedGroceries sut
        origin = groceries !! 3 # orCrash
        destination = groceries !! 0 # orCrash # GroceryList.InfrontOf
        actual =
          map GroceryList.entryDescription
            $ GroceryList.sortedGroceries
            $ GroceryList.moveGrocery { origin, destination } sut
      actual `shouldEqual`
        [ "grocery 3"
        , "grocery 0"
        , "grocery 1"
        , "grocery 2"
        , "grocery 4"
        , "grocery 5"
        ]

    it "move grocery behind works" do
      sut <- groceryListWith { groceriesAmount: 6 }
      let
        groceries = GroceryList.sortedGroceries sut
        origin = groceries !! 3 # orCrash
        destination = groceries !! 5 # orCrash # GroceryList.Behind
        actual =
          map GroceryList.entryDescription
            $ GroceryList.sortedGroceries
            $ GroceryList.moveGrocery { origin, destination } sut
      actual `shouldEqual`
        [ "grocery 0"
        , "grocery 1"
        , "grocery 2"
        , "grocery 4"
        , "grocery 5"
        , "grocery 3"
        ]
  where
  crash _ = unsafeCrashWith "incorrect hardcoded index"
  orCrash = Maybe.fromMaybe' crash

spec :: Spec Unit
spec =
  describe "GroceryList" do
    moveGrocerySpec
