{-# LANGUAGE OverloadedStrings #-}

module CodegenSpec (spec) where

import Codegen
import Data.Aeson (Value, eitherDecode, encode, object, (.=))
import Data.List (isInfixOf)
import Test.Hspec

fixture :: Api
fixture =
  Api
    { apiVersion = "Godot Engine test",
      apiPrecision = "single",
      apiSizes = [("Vector2", 8), ("AABB", 16), ("RID", 8), ("Array", 8)],
      apiLayouts =
        [ ("Vector2", [Member "y" 4 "float", Member "x" 0 "float"]),
          ("AABB", [Member "position" 0 "Vector2", Member "size" 8 "Vector2"])
        ],
      apiBuiltins =
        [ Builtin "int" False,
          Builtin "String" True,
          Builtin "Vector2" False,
          Builtin "AABB" False,
          Builtin "RID" False,
          Builtin "Array" True
        ],
      apiVariantTypes = [("TYPE_NIL", 0), ("TYPE_ARRAY", 28)]
    }

render :: Api -> String
render = either error id . renderTypes

-- | The smallest document the parser accepts.
document :: Value
document =
  object
    [ "header" .= object ["version_full_name" .= text "Godot", "precision" .= text "single"],
      "builtin_class_sizes"
        .= [ configuration "float_32" ["sizes" .= [named "Array" ["size" .= int 4]]],
             configuration "float_64" ["sizes" .= [named "Array" ["size" .= int 8]]]
           ],
      "builtin_class_member_offsets" .= [configuration "float_64" ["classes" .= ([] :: [Value])]],
      "builtin_classes" .= [named "Array" ["has_destructor" .= True]],
      "global_enums"
        .= [named "Variant.Type" ["values" .= [named "TYPE_ARRAY" ["value" .= int 28]]]]
    ]
  where
    configuration name rest = object (("build_configuration" .= text name) : rest)
    named name rest = object (("name" .= text name) : rest)
    text = id :: String -> String
    int = id :: Int -> Int

spec :: Spec
spec = do
  describe "parsing" $
    it "reads the float_64 build configuration" $
      case eitherDecode (encode document) of
        Left message -> expectationFailure message
        Right api -> do
          apiSizes api `shouldBe` [("Array", 8)]
          apiVariantTypes api `shouldBe` [("TYPE_ARRAY", 28)]

  describe "fieldPrefix" $
    it "lowers the leading capitals" $
      map fieldPrefix ["Vector2", "AABB", "RID", "Transform2D"]
        `shouldBe` ["vector2", "aabb", "rid", "transform2D"]

  describe "renderTypes" $ do
    it "orders record fields by their offsets" $
      render fixture
        `shouldSatisfy` isInfixOf
          "data Vector2 = Vector2\n  { vector2X :: !Float,\n    vector2Y :: !Float\n  }"

    it "nests types with a fixed layout" $
      render fixture `shouldSatisfy` isInfixOf "aabbSize :: !Vector2"

    it "renders a type without destructor as a number" $
      render fixture `shouldSatisfy` isInfixOf "newtype RID = RID Word64"

    it "renders a type with a destructor as a handle, renaming Array" $ do
      render fixture `shouldSatisfy` isInfixOf "newtype GArray = GArray Handle"
      render fixture `shouldSatisfy` isInfixOf "opaqueType _ = 28"

    it "generates nothing for converted and primitive types" $ do
      render fixture `shouldSatisfy` (not . isInfixOf "newtype String")
      render fixture `shouldSatisfy` (not . isInfixOf "newtype int")

    it "rejects double precision" $
      renderTypes fixture {apiPrecision = "double"}
        `shouldBe` Left "Unsupported precision: double"

    it "rejects members which do not fill their type" $
      renderTypes fixture {apiLayouts = [("Vector2", [Member "x" 0 "float"])]}
        `shouldBe` Left "The members of Vector2 do not fill it"

    it "rejects an unknown member type" $
      renderTypes fixture {apiLayouts = [("Vector2", [Member "x" 0 "quad"])]}
        `shouldBe` Left "Unknown member type quad in Vector2"

  describe "renderVariant" $ do
    it "has a constructor for every type, in the order of their numbers" $
      renderVariant variants
        `shouldSatisfy` either
          (const False)
          ( isInfixOf
              "data Variant\n  = VariantNil\n  | VariantBool !Bool\n  | VariantString !String\n  | VariantVector2 !Vector2\n  | VariantObject !Object\n  | VariantArray !GArray\n"
          )

    it "reads and writes each kind of value in its own way" $ do
      let output = either error id (renderVariant variants)
      mapM_
        (\expected -> output `shouldSatisfy` isInfixOf expected)
        [ "VariantNil -> withNilVariant ctx action",
          "VariantBool x -> withStorableVariant ctx 1 (fromBool x :: Word8) action",
          "VariantString x -> withStringVariant ctx x action",
          "VariantVector2 x -> withStorableVariant ctx 5 x action",
          "VariantObject x -> withObjectVariant ctx x action",
          "VariantArray x -> withOpaqueVariant ctx x action",
          "0 -> pure VariantNil",
          "4 -> VariantString <$> peekStringVariant ctx variant",
          "24 -> VariantObject <$> peekObjectVariant ctx variant",
          "28 -> VariantArray <$> peekOpaqueVariant ctx variant"
        ]

    it "ignores the number of types" $
      renderVariant variants `shouldSatisfy` either (const False) (not . isInfixOf "VariantMax")

    it "rejects a type which is not a built-in one" $
      renderVariant variants {apiVariantTypes = [("TYPE_QUAD", 1)]}
        `shouldBe` Left "No built-in type for TYPE_QUAD"
  where
    variants =
      fixture
        { apiBuiltins =
            [ Builtin "Nil" False,
              Builtin "bool" False,
              Builtin "String" True,
              Builtin "Vector2" False,
              Builtin "Array" True
            ],
          -- Deliberately out of order
          apiVariantTypes =
            [ ("TYPE_ARRAY", 28),
              ("TYPE_NIL", 0),
              ("TYPE_BOOL", 1),
              ("TYPE_STRING", 4),
              ("TYPE_VECTOR2", 5),
              ("TYPE_OBJECT", 24),
              ("TYPE_MAX", 39)
            ]
        }
