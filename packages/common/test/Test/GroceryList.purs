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

reorderSpec :: Spec Unit
reorderSpec =
  describe "reorder" do
    it "works" do
      ids <- genIds 0 5
      let
        sut =
          Array.foldl upsertGrocery emptyGroceryList
            $ Array.mapWithIndex Tuple ids
        groceries =
          Array.sortBy
            ( \a b -> compare
                (GroceryList.entrySortIndex a)
                (GroceryList.entrySortIndex b)
            )
            $ GroceryList.groceries sut
        source = groceries !! 3 # orCrash
        target = groceries !! 1 # orCrash
        actual =
          map GroceryList.entryDescription
            $ Array.sortBy
                ( \a b -> compare (GroceryList.entrySortIndex a)
                    (GroceryList.entrySortIndex b)
                )
            $ GroceryList.groceries
            $ GroceryList.reorder { source, target } sut
      actual `shouldEqual`
        [ "grocery 0"
        , "grocery 3"
        , "grocery 1"
        , "grocery 2"
        , "grocery 4"
        , "grocery 5"
        ]
  where
  crash _ = unsafeCrashWith "incorrect hardcoded index"
  orCrash = Maybe.fromMaybe' crash
  upsertGrocery groceryList (Tuple index id) =
    snd $ GroceryList.upsertGrocery'
      (Just index)
      id
      ("grocery " <> show index)
      (Amount.unitless 1.0)
      groceryList

spec :: Spec Unit
spec =
  describe "GroceryList" do
    reorderSpec
