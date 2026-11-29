module Common.Test.GroceryList (spec) where

import Prelude

import Common.Amount as Amount
import Common.Extensions.ULID as ULIDE
import Common.GroceryEntryId (GroceryEntryId)
import Common.GroceryList (GroceryEntry, GroceryList)
import Common.GroceryList as GroceryList
import Common.GroceryListId (GroceryListId)
import Common.Id as Id
import Data.Argonaut as J
import Data.Array (fold, (!!), (..))
import Data.Array as Array
import Data.Codec.Argonaut as CA
import Data.Either (Either)
import Data.Either as Either
import Data.Maybe as Maybe
import Data.Traversable (for)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Class (liftEffect)
import Partial.Unsafe (unsafeCrashWith)
import Simple.ULID as ULID
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldContain)

rawGroceryId :: String
rawGroceryId = "01KNEQ7KMSBM0Q4XP56C6YP3NG"

rawGroceryListId :: String
rawGroceryListId = "01KYT1C1V8PFXTV7NH74VKSF4K"

groceryId :: GroceryEntryId
groceryId = Id.MkId
  $ Either.fromRight' crash
  $ ULIDE.parse rawGroceryId
  where
  crash _ = unsafeCrashWith "invalid hardcoded ulid"

groceryListId :: GroceryListId
groceryListId = Id.MkId
  $ Either.fromRight' crash
  $ ULIDE.parse rawGroceryListId
  where
  crash _ = unsafeCrashWith "invalid hardcoded ulid"

quoted :: String -> String
quoted x = fold [ "\"", x, "\"" ]

decode :: J.Json -> Either CA.JsonDecodeError GroceryEntry
decode = CA.decode GroceryList.entryCodec

parseJson :: String -> J.Json
parseJson = J.parseJson >>> Either.fromRight' crash
  where
  crash _ = unsafeCrashWith "invalid hardcoded json"

emptyGroceryList :: GroceryList
emptyGroceryList = GroceryList.createEmpty groceryListId

grocery :: GroceryEntry
grocery =
  GroceryList.upsertGrocery
    groceryId
    "Tomatoes"
    (Amount.unitless 1.0)
    emptyGroceryList
    # fst

codecSpec :: Spec Unit
codecSpec =
  describe "codec" do
    it "deserialization works for grocery" do
      let
        actual = decode $ parseJson
          ( fold
              [ """{"amount":{"tag": "unitless", "value":1},"checked":false,"description":"Tomatoes","id":"""
              , quoted rawGroceryId
              , ""","sortIndex": 0}"""
              ]
          )
      actual `shouldContain` grocery

reorderSpec :: Spec Unit
reorderSpec =
  describe "reorder" do
    it "works" do
      ids <- liftEffect $ for (0 .. 5) \_ -> Id.MkId <$> ULID.genULID ULIDE.prng
      let
        sut =
          Array.foldl upsertGrocery emptyGroceryList
            $ Array.mapWithIndex Tuple ids
        groceries = GroceryList.groceries sut
        source = groceries !! 3 # Maybe.fromMaybe'
          (\_ -> unsafeCrashWith "incorrect hardcoded index")
        target = groceries !! 1 # Maybe.fromMaybe'
          (\_ -> unsafeCrashWith "incorrect hardcoded index")
        actual = GroceryList.reorder { source, target }
      void $ ?r
      pure unit
  where
  upsertGrocery groceryList (Tuple index id) =
    snd $ GroceryList.upsertGrocery
      id
      ("grocery " <> show index)
      (Amount.unitless 1.0)
      groceryList

spec :: Spec Unit
spec =
  describe "GroceryList" do
    reorderSpec
