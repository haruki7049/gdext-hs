{-# LANGUAGE OverloadedStrings #-}

module CodegenSpec (spec) where

import Codegen
import Data.Aeson (Value, eitherDecode, encode, object, (.=))
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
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
        [ emptyBuiltin "int" False,
          emptyBuiltin "String" True,
          emptyBuiltin "Vector2" False,
          emptyBuiltin "AABB" False,
          emptyBuiltin "RID" False,
          emptyBuiltin "Array" True
        ],
      apiVariantTypes = [("TYPE_NIL", 0), ("TYPE_ARRAY", 28)],
      apiOperators = [],
      apiClasses = [],
      apiUtilities = [],
      apiSingletons = [],
      apiEnums = [],
      apiDocs = Map.empty,
      apiSignals = []
    }

render :: Api -> String
render = either error id . renderTypes

-- | The smallest document the parser accepts, with the given classes.
documentWith :: [Value] -> Value
documentWith classes =
  object
    [ "header" .= object ["version_full_name" .= text "Godot", "precision" .= text "single"],
      "builtin_class_sizes"
        .= [ configuration "float_32" ["sizes" .= [named "Array" ["size" .= int 4]]],
             configuration "float_64" ["sizes" .= [named "Array" ["size" .= int 8]]]
           ],
      "builtin_class_member_offsets" .= [configuration "float_64" ["classes" .= ([] :: [Value])]],
      "builtin_classes" .= [named "Array" ["has_destructor" .= True, "is_keyed" .= False]],
      "global_enums"
        .= [ named "Variant.Type" ["values" .= [named "TYPE_ARRAY" ["value" .= int 28]]],
             named "Variant.Operator" ["values" .= ([] :: [Value])]
           ],
      "classes" .= classes,
      "utility_functions" .= ([] :: [Value]),
      "singletons" .= ([] :: [Value])
    ]
  where
    configuration name rest = object (("build_configuration" .= text name) : rest)
    named name rest = object (("name" .= text name) : rest)
    text = id :: String -> String
    int = id :: Int -> Int

-- | A class with a method whose arguments and result are objects, of which the
-- first argument and the result are marked as never null.
markedClass :: Value
markedClass =
  object
    [ "name" .= text "Node",
      "brief_description" .= text "Brief.",
      "description" .= text "Long.",
      "is_refcounted" .= False,
      "is_instantiable" .= True,
      "methods"
        .= [ object
               [ "name" .= text "pick",
                 "description" .= text "Picks.",
                 "hash" .= (1 :: Int),
                 "is_virtual" .= False,
                 "is_static" .= False,
                 "is_vararg" .= False,
                 "arguments"
                   .= [ object ["type" .= text "Node", "meta" .= text "required"],
                        object ["type" .= text "Node"],
                        object ["type" .= text "int", "meta" .= text "int32"]
                      ],
                 "return_value" .= object ["type" .= text "Node", "meta" .= text "required"]
               ]
           ]
    ]
  where
    text = id :: String -> String

spec :: Spec
spec = do
  describe "parsing" $ do
    it "reads the float_64 build configuration" $
      case eitherDecode (encode (documentWith [])) of
        Left message -> expectationFailure message
        Right api -> do
          apiSizes api `shouldBe` [("Array", 8)]
          apiVariantTypes api `shouldBe` [("TYPE_ARRAY", 28)]

    it "collects the descriptions which say something" $
      case eitherDecode (encode (documentWith [markedClass])) of
        Left message -> expectationFailure message
        Right api -> Map.toList (apiDocs api) `shouldBe` [(["class", "Node"], "Brief.\nLong."), (["method", "Node", "pick"], "Picks.")]

    it "tells the objects which are marked as never null" $
      case eitherDecode (encode (documentWith [markedClass])) of
        Left message -> expectationFailure message
        Right api -> do
          let methods = concatMap classMethods (apiClasses api)
          map methodArguments methods `shouldBe` [["required::Node", "Node", "int"]]
          map methodReturn methods `shouldBe` [Just "required::Node"]

  describe "fieldPrefix" $
    it "lowers the leading capitals" $
      map fieldPrefix ["Vector2", "AABB", "RID", "Transform2D"]
        `shouldBe` ["vector2", "aabb", "rid", "transform2D"]

  describe "renderTypes" $ do
    it "does not export the constructor of objects, which could make a null one" $ do
      render fixture `shouldSatisfy` isInfixOf "  ( Obj,\n    ObjectTag,\n    Object,\n    borrowedObject,"
      render fixture `shouldSatisfy` (not . isInfixOf "Obj (..)")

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
              "data Variant\n  = VariantNil\n  | VariantBool !Bool\n  | VariantString !String\n  | VariantVector2 !Vector2\n  | VariantObject !(Maybe Object)\n  | VariantArray !GArray\n"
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

  describe "renderBuiltins" $ do
    it "renders one module for each letter, empty ones included" $ do
      let modules = either error id (renderBuiltins functions)
      length modules `shouldBe` 26
      (modules !! 4) `shouldSatisfy` isInfixOf "module Godot.Builtin.E () where"

    it "renders a method with the number of its type and its hash" $
      moduleOf 'V'
        `shouldSatisfy` isInfixOf
          "vector2Length :: Vector2 -> GodotM Double\nvector2Length self =\n  C.withContext $ \\ctx -> S.resultStorable (S.method ctx 5 \"length\" 11 (Just (C.argStorable self)) [])"

    it "passes every argument of a variadic method as a Variant" $
      moduleOf 'A'
        `shouldSatisfy` isInfixOf "(map (V.argVariant ctx) ([V.VariantInt a0] ++ rest))"

    it "constructs into an uninitialized destination" $
      moduleOf 'A'
        `shouldSatisfy` isInfixOf
          "arrayNew =\n  C.withContext $ \\ctx -> S.constructedOpaque ctx (S.constructor ctx 28 0 [])"

    it "treats the operand Variant as nil" $
      moduleOf 'V'
        `shouldSatisfy` isInfixOf
          "vector2OpEqNil self =\n  C.withContext $ \\ctx -> S.resultBool (S.operator ctx 0 5 0 (C.argStorable self) (Just S.nilArg))"

    it "generates only the operators with another kind of operand for primitive types" $ do
      moduleOf 'I'
        `shouldSatisfy` isInfixOf "intOpEqVector2 :: Int64 -> Vector2 -> GodotM Bool"
      mapM_
        (\unwanted -> moduleOf 'I' `shouldSatisfy` (not . isInfixOf unwanted))
        ["intOpEqInt", "intOpEqNil", "intOpNeg", "intNew"]

    it "copies a value which is changed, and changes an opaque one in place" $ do
      moduleOf 'V'
        `shouldSatisfy` isInfixOf
          "vector2SetIndexed :: Vector2 -> Int64 -> Double -> GodotM Vector2"
      moduleOf 'A'
        `shouldSatisfy` isInfixOf
          "arraySetIndexed :: GArray -> Int64 -> Int64 -> GodotM ()"

    it "lets the methods of a singleton and of its ancestors take a receiver" $ do
      let api =
            engine
              { apiClasses =
                  [ Class "Object" False True [Method "get_class" 1 [] (Just "String") False False] Nothing [],
                    Class "Node" False True [Method "get_name" 2 [] (Just "String") False False] (Just "Object") [],
                    Class
                      "SceneTree"
                      False
                      False
                      [ Method "quit" 3 ["int"] Nothing False False,
                        Method "make" 4 [] Nothing True False
                      ]
                      (Just "Object")
                      []
                  ]
              }
          rendered letter = either error id (renderClasses api) !! (fromEnum letter - fromEnum 'A')
      rendered 'S'
        `shouldSatisfy` isInfixOf "sceneTreeQuit :: (R.SceneTreeReceiver receiver) => receiver -> Int64 -> GodotM ()\nsceneTreeQuit receiver a0 =\n  R.sceneTreeReceiver receiver >>= \\self -> "
      rendered 'S' `shouldSatisfy` isInfixOf "sceneTreeMake :: GodotM ()"
      rendered 'S' `shouldSatisfy` isInfixOf "import qualified Godot.Singletons as R"
      rendered 'O' `shouldSatisfy` isInfixOf "objectGetClass :: (R.ObjectReceiver receiver) => receiver -> GodotM String"
      rendered 'N' `shouldSatisfy` isInfixOf "nodeGetName :: (Obj (O.ObjectTag (O.NodeTag s_self))) -> GodotM String"
      rendered 'N' `shouldSatisfy` (not . isInfixOf "Godot.Singletons")

    it "rejects two functions with the same name" $
      renderBuiltins functions {apiBuiltins = apiBuiltins functions ++ apiBuiltins functions}
        `shouldSatisfy` either (isInfixOf "Functions with the same name") (const False)

  describe "renderClasses" $ do
    it "renders one module for each letter" $
      length (either error id (renderClasses engine)) `shouldBe` 26

    it "constructs a class according to its reference counting" $ do
      classModule 'N' `shouldSatisfy` isInfixOf "newNode :: GodotM O.Node\nnewNode =\n  C.unsafeRetypeObject <$> C.constructObject \"Node\""
      classModule 'R'
        `shouldSatisfy` isInfixOf "newResource =\n  C.unsafeRetypeObject <$> C.newRefCounted \"Resource\""
      classModule 'S' `shouldSatisfy` (not . isInfixOf "newSceneTree")

    it "receives an object according to what is known about its class" $ do
      classModule 'N' `shouldSatisfy` isInfixOf "S.resultBorrowed (S.classMethod ctx \"Node\" \"get_tree\""
      classModule 'N' `shouldSatisfy` isInfixOf "S.resultOwned ctx (S.classMethod ctx \"Node\" \"make\""
      classModule 'R'
        `shouldSatisfy` isInfixOf "S.resultObject ctx (S.classMethod ctx \"Resource\" \"get\""

    it "calls a static method without self, and passes enums, pointers and typed arrays" $ do
      classModule 'N'
        `shouldSatisfy` isInfixOf "nodeMake :: Godot.Enums.N.NodeMode -> Ptr () -> GArray -> GodotM (Maybe O.Resource)"
      classModule 'N' `shouldSatisfy` isInfixOf "\"make\" 2 Nothing"

    it "leaves out the methods with a variable number of arguments" $
      classModule 'N' `shouldSatisfy` (not . isInfixOf "nodeCall")

    it "renders an accessor for a singleton" $
      classModule 'S'
        `shouldSatisfy` isInfixOf "sceneTreeSingleton :: GodotM O.SceneTree\nsceneTreeSingleton =\n  C.unsafeRetypeObject <$> C.singletonObject \"SceneTree\""

    it "rejects two functions with the same name" $
      renderClasses engine {apiClasses = apiClasses engine ++ apiClasses engine}
        `shouldSatisfy` either (isInfixOf "Functions with the same name") (const False)

  describe "renderEnums" $ do
    let freeze = Enumeration "RigidBody3D.FreezeMode" False [("FREEZE_MODE_STATIC", 0), ("FREEZE_MODE_KINEMATIC", 1)]
        resource = Enumeration "Mask" True [("MASK_ONE", 1), ("MASK_FIRST", 1), ("MASK_LESS", -1)]
        output = either error id (renderEnums fixture {apiEnums = [freeze, resource]})
        of' letter = output !! (fromEnum letter - fromEnum 'A')

    it "names the values after the type, without the words they share" $ do
      map fst (enumConstructors freeze) `shouldBe` ["RigidBody3DFreezeModeStatic", "RigidBody3DFreezeModeKinematic"]
      enumConstructors (Enumeration "Key" False [("KEY_NONE", 0)]) `shouldBe` [("KeyNone", 0)]
      map fst (enumConstructors (Enumeration "Error" False [("OK", 0), ("ERR_BUSY", 1)])) `shouldBe` ["ErrorOk", "ErrorErrBusy"]

    it "renders a data type with a constructor for the numbers which are not listed" $ do
      of' 'R' `shouldSatisfy` isInfixOf "data RigidBody3DFreezeMode\n  = RigidBody3DFreezeModeStatic\n  | RigidBody3DFreezeModeKinematic\n  | RigidBody3DFreezeModeUnrecognized !Int64"
      of' 'R' `shouldSatisfy` isInfixOf "    _ -> RigidBody3DFreezeModeUnrecognized number"

    it "orders the values by their numbers" $
      of' 'R' `shouldSatisfy` isInfixOf "instance Ord RigidBody3DFreezeMode where\n  compare = comparing E.toRaw"

    it "does not export that constructor" $
      of' 'R' `shouldSatisfy` isInfixOf "  ( RigidBody3DFreezeMode (RigidBody3DFreezeModeStatic, RigidBody3DFreezeModeKinematic)\n  )"

    it "makes a pattern synonym of a second name of a number" $ do
      of' 'M' `shouldSatisfy` isInfixOf "pattern MaskFirst :: Mask\npattern MaskFirst = MaskOne"
      of' 'M' `shouldSatisfy` isInfixOf "    -1 -> MaskLess"

    it "renders a module for every letter" $ do
      length output `shouldBe` 26
      of' 'A' `shouldSatisfy` isInfixOf "module Godot.Enums.A () where"

    it "rejects two values with the same name" $
      renderEnums fixture {apiEnums = [Enumeration "A" False [("B_C", 0)], Enumeration "A" False []]}
        `shouldSatisfy` either (isInfixOf "same name") (const False)

    it "passes enumerations and flags in the calls of classes" $ do
      let api = engine {apiClasses = [Class "Node" False True [Method "set" 1 ["bitfield::Mask"] (Just "enum::Mask") False False] Nothing []], apiSingletons = [], apiEnums = [resource]}
          node = either error id (renderClasses api) !! 13
      node `shouldSatisfy` isInfixOf "nodeSet :: (Obj (O.NodeTag s_self)) -> (E.Flags Godot.Enums.M.Mask) -> GodotM Godot.Enums.M.Mask"
      node `shouldSatisfy` isInfixOf "E.fromRaw <$> S.resultStorable"
      node `shouldSatisfy` isInfixOf "C.argStorable (E.flagsToRaw a0)"
      node `shouldSatisfy` isInfixOf "import qualified Godot.Enums.M"

  describe "renderUtility" $ do
    it "prefixes the names" $
      either error id (renderUtility engine)
        `shouldSatisfy` isInfixOf "gdSin :: Double -> GodotM Double"

    it "does not wrap the fixed arguments of a variadic function which are Variants" $
      either error id (renderUtility engine)
        `shouldSatisfy` isInfixOf "(map (V.argVariant ctx) ([a0] ++ rest))"
  describe "objects" $ do
    let marked =
          engine
            { apiClasses =
                [ Class "Object" False True [] Nothing [],
                  Class
                    "Node"
                    False
                    True
                    [ Method "pick" 1 ["required::Node", "Node"] (Just "required::Node") True False,
                      Method "find" 2 [] (Just "Node") True False
                    ]
                    (Just "Object")
                    [virtualMethod "_swap" ["required::Node", "Node"] (Just "required::Node")]
                ],
              apiSingletons = []
            }
        node = either error id (renderClasses marked) !! 13
        virtuals = either error id (renderVirtuals marked) !! 13

    it "can be nothing unless they are marked as never null" $ do
      node `shouldSatisfy` isInfixOf "nodePick :: (Obj (O.ObjectTag (O.NodeTag s_a0))) -> (Maybe (Obj (O.ObjectTag (O.NodeTag s_a1)))) -> GodotM O.Node"
      node `shouldSatisfy` isInfixOf "[C.argObject a0, C.argNullableObject a1]"
      node `shouldSatisfy` isInfixOf "nodeFind :: GodotM (Maybe O.Node)"

    it "checks a result which is marked" $ do
      node `shouldSatisfy` isInfixOf "C.requireObject \"the result of nodePick\" =<< S.resultBorrowed"
      node `shouldSatisfy` (not . isInfixOf "the result of nodeFind")

    it "are typed the same in virtual methods, whose marked arguments are checked" $ do
      virtuals `shouldSatisfy` isInfixOf "(O.Node -> (Maybe O.Node) -> GodotM O.Node)"
      virtuals `shouldSatisfy` isInfixOf "a0 <- C.requireObject \"argument 0 of nodeVirtualSwap\" =<< S.argumentBorrowed arguments 0"
      virtuals `shouldSatisfy` isInfixOf "a1 <- S.argumentBorrowed arguments 1"
      virtuals `shouldSatisfy` isInfixOf "S.returnObject result . Just $ value"

    it "are passed to a variadic function as Variants" $
      either error id (renderUtility marked {apiUtilities = [Method "print" 6 ["required::Object"] Nothing True True]})
        `shouldSatisfy` isInfixOf "([V.VariantObject (Just (C.unsafeRetypeObject a0))] ++ rest)"

    it "cannot be marked if they are not objects" $
      renderUtility marked {apiUtilities = [Method "sin" 5 ["required::int"] Nothing True False]}
        `shouldBe` Left "A required type which is not an object: int"

  describe "descriptions" $ do
    let api =
          engine
            { apiDocs =
                Map.fromList
                  [ (["class", "Node"], "A [Resource] user."),
                    (["method", "Node", "get_tree"], "Gets the tree."),
                    (["method", "Node", "_process"], "Runs."),
                    (["class", "Resource"], "Data."),
                    (["value", "Node.Mode", "MODE_A"], "The first."),
                    (["utility", "sin"], "The sine.")
                  ]
            }
        letter modules of' = either error id (modules api) !! (fromEnum of' - fromEnum 'A')

    it "comment the functions of classes and the utility functions" $ do
      letter renderClasses 'N' `shouldSatisfy` isInfixOf "-- | Gets the tree.\nnodeGetTree ::"
      either error id (renderUtility api) `shouldSatisfy` isInfixOf "-- | The sine.\ngdSin ::"

    it "comment virtual methods" $
      letter renderVirtuals 'N' `shouldSatisfy` isInfixOf "-- | Runs.\nnodeVirtualProcess ::"

    it "comment the types of classes and their values, naming other classes" $ do
      let tags = either error id (renderClassTags api)
      tags `shouldSatisfy` isInfixOf "-- | A @Resource@ user.\nnodeClass ::"
      let types = either error id (renderClassTypes api)
      types `shouldSatisfy` isInfixOf "-- | A @Resource@ user.\ndata NodeTag sub"
      types `shouldSatisfy` isInfixOf "-- | A @Resource@ user.\ntype Node = Obj"

    it "comment the values of enumerations" $
      letter renderEnums 'N' `shouldSatisfy` isInfixOf "data NodeMode\n  = -- | The first.\n    NodeModeA\n"

    it "comment built-in types and their members" $ do
      let rendered =
            render
              fixture
                { apiDocs =
                    Map.fromList
                      [(["builtin", "Vector2"], "A pair."), (["member", "Vector2", "x"], "The first.")]
                }
      rendered `shouldSatisfy` isInfixOf "-- | A pair.\ndata Vector2 = Vector2\n  { -- | The first.\n    vector2X :: !Float,"

  describe "renderApi" $ do
    let output = renderApi engine

    it "imports and re-exports every other generated module" $
      mapM_
        ( \name -> do
            output `shouldSatisfy` isInfixOf ("\nimport " ++ name ++ "\n")
            output `shouldSatisfy` isInfixOf ("module " ++ name)
        )
        ["Godot.Types", "Godot.Variant", "Godot.Builtin.A", "Godot.Classes.Z", "Godot.Utility", "Godot.Enums.N", "Godot.ClassTags", "Godot.Singletons", "Godot.Virtuals.N"]

    it "does not import itself" $
      output `shouldSatisfy` (not . isInfixOf "import Godot.Api")

  describe "renderClassTypes" $ do
    let types = either error id (renderClassTypes engine)

    it "stands for each class and its ancestors with a type" $ do
      types `shouldSatisfy` isInfixOf "type Node = Obj (ObjectTag (NodeTag ()))"
      types `shouldSatisfy` (not . isInfixOf "type Object =")

    it "names the classes which the type of an object lists" $
      types `shouldSatisfy` isInfixOf "instance (ObjectClass sub) => ObjectClass (NodeTag sub) where\n  classChain = ownClass \"Node\""

    it "takes objects of derived classes as ones of a class" $ do
      types `shouldSatisfy` isInfixOf "asNode :: Obj (ObjectTag (NodeTag sub)) -> Node"
      types `shouldSatisfy` isInfixOf "asObject :: Obj c -> Object"

  describe "renderKinds" $ do
    let kinds = either error id (renderKinds engine)
        of' letter = kinds !! (fromEnum letter - fromEnum 'A')

    it "has a sum type for a class with derived ones, which lists them all" $ do
      of' 'O' `shouldSatisfy` isInfixOf "data ObjectKind\n  = ObjectKindItself !O.Object\n  | ObjectKindNode !O.Node\n  | ObjectKindResource !O.Resource\n  | ObjectKindSceneTree !O.SceneTree"
      of' 'O' `shouldSatisfy` isInfixOf "objectKind :: C.Obj (O.ObjectTag sub) -> C.GodotM ObjectKind"

    it "has none for a class without derived ones" $
      of' 'N' `shouldSatisfy` isInfixOf "module Godot.Kinds.N () where"

  describe "renderEngineClasses" $
    it "lists derived classes before their ancestors" $
      either error id (renderEngineClasses engine)
        `shouldSatisfy` isInfixOf "deepestFirst =\n  [ \"Node\",\n    \"Resource\",\n    \"SceneTree\",\n    \"Object\"\n  ]"

  describe "renderSignals" $ do
    let api =
          engine
            { apiSignals =
                [ SignalSpec "Node" "picked" ["float", "Resource", "Object", "String"],
                  SignalSpec "Node" "raw" ["const void*"]
                ],
              apiDocs = Map.fromList [(["signal", "Node", "picked"], "Picked.")]
            }
        node = either error id (renderSignals api) !! 13

    it "types a description for the class and those derived from it" $
      node `shouldSatisfy` isInfixOf "-- | Picked.\nnodeSignalPicked :: S.ObjectSignal (T.ObjectTag (T.NodeTag sub)) (Double -> (Maybe O.Resource) -> (Maybe Object) -> String -> GodotM ())"

    it "reads the arguments by their types, and checks the classes of objects" $ do
      node `shouldSatisfy` isInfixOf "[v0, v1, v2, v3] -> do"
      node `shouldSatisfy` isInfixOf "V.VariantFloat x -> Just x; V.VariantInt x -> Just (fromIntegral x); _ -> Nothing"
      node `shouldSatisfy` isInfixOf "a1 <- S.objectArgument \"argument 1 of nodeSignalPicked\" T.resourceClass v1"
      node `shouldSatisfy` isInfixOf "a2 <- S.anyObjectArgument \"argument 2 of nodeSignalPicked\" v2"
      node `shouldSatisfy` isInfixOf "V.VariantString x -> Just x; V.VariantStringName x -> Just x"

    it "passes the arguments on as Variants, for emitting" $
      node `shouldSatisfy` isInfixOf "(\\send a0 a1 a2 a3 -> send [V.VariantFloat a0, V.VariantObject (fmap O.asObject a1), V.VariantObject a2, V.VariantString a3])"

    it "leaves out signals with pointers" $
      node `shouldSatisfy` (not . isInfixOf "nodeSignalRaw")

  describe "renderClassTags" $
    it "lists a class and its ancestors in the type of its value" $ do
      let tags = either error id (renderClassTags engine)
      tags `shouldSatisfy` isInfixOf "nodeClass :: EngineClass (ObjectTag (NodeTag ()))\nnodeClass = unsafeEngineClass \"Node\""

  describe "renderSingletons" $
    it "names each singleton, which stands for its class and the ancestors" $ do
      let singletons = either error id (renderSingletons engine)
      singletons `shouldSatisfy` isInfixOf "data SceneTreeSingleton = SceneTreeSingleton"
      singletons `shouldSatisfy` isInfixOf "class SceneTreeReceiver receiver where\n  sceneTreeReceiver :: receiver -> C.GodotM (C.Obj ())"
      singletons `shouldSatisfy` isInfixOf "instance SceneTreeReceiver (C.Obj (O.ObjectTag (O.SceneTreeTag sub))) where\n  sceneTreeReceiver = pure . C.unsafeRetypeObject"
      singletons `shouldSatisfy` isInfixOf "instance SceneTreeReceiver SceneTreeSingleton where\n  sceneTreeReceiver = (\\_ -> C.unsafeRetypeObject <$> C.singletonObject \"SceneTree\")"
      singletons `shouldSatisfy` isInfixOf "instance ObjectReceiver SceneTreeSingleton where"
      singletons `shouldSatisfy` (not . isInfixOf "NodeReceiver")

  describe "renderVirtuals" $ do
    let node = either error id (renderVirtuals engine) !! 13

    it "types a description for the class and those derived from it" $
      node `shouldSatisfy` isInfixOf "nodeVirtualProcess :: V.VirtualMethod (T.ObjectTag (T.NodeTag sub)) (Double -> GodotM ())"

    it "reads the arguments by their types" $ do
      node `shouldSatisfy` isInfixOf "((Maybe O.Resource) -> Godot.Enums.N.NodeMode -> GodotM Bool)"
      node `shouldSatisfy` isInfixOf "a0 <- S.argumentReference ctx arguments 0"
      node `shouldSatisfy` isInfixOf "a1 <- E.fromRaw <$> S.argumentStorable arguments 1"

    it "writes the result, with a default for plain memory" $ do
      node `shouldSatisfy` isInfixOf "V.unsafeVirtualMethod \"_pick\" (S.defaultStorable (Proxy :: Proxy Word8))"
      node `shouldSatisfy` isInfixOf "S.returnBool result value"
      node `shouldSatisfy` isInfixOf "V.unsafeVirtualMethod \"_process\" S.noDefault"

    it "assigns to a typed array, which keeps its type" $
      node `shouldSatisfy` isInfixOf "S.returnTypedArray ctx 99 result value"

    it "leaves out methods with pointers" $
      node `shouldNotSatisfy` isInfixOf "_raw"
  where
    virtualMethod name arguments result = Method name 0 arguments result False False

    classModule letter =
      either error id (renderClasses engine) !! (fromEnum letter - fromEnum 'A')

    engine =
      fixture
        { apiClasses =
            [ Class "Object" False True [] Nothing [],
              Class
                "Node"
                False
                True
                [ Method "get_tree" 1 [] (Just "SceneTree") False False,
                  Method
                    "make"
                    2
                    ["enum::Node.Mode", "const void*", "typedarray::int"]
                    (Just "Resource")
                    True
                    False,
                  Method "call" 3 ["StringName"] (Just "Variant") False True
                ]
                (Just "Object")
                [ virtualMethod "_process" ["float"] Nothing,
                  virtualMethod "_pick" ["Resource", "enum::Node.Mode"] (Just "bool"),
                  virtualMethod "_names" [] (Just "typedarray::int"),
                  virtualMethod "_raw" ["const void*"] Nothing
                ],
              Class
                "Resource"
                True
                True
                [Method "get" 4 ["Resource"] (Just "Object") False False]
                (Just "Object")
                [],
              Class "SceneTree" False False [] (Just "Object") []
            ],
          apiBuiltins =
            [ if builtinName b == "Array" then b {builtinMethods = [Method "assign" 99 ["Array"] Nothing False False]} else b
            | b <- apiBuiltins fixture
            ],
          apiSingletons = [("SceneTree", "SceneTree")],
          apiEnums = [Enumeration "Node.Mode" False [("MODE_A", 0)]],
          apiUtilities =
            [ Method "sin" 5 ["float"] (Just "float") True False,
              Method "print" 6 ["Variant"] Nothing True True
            ]
        }

    variants =
      fixture
        { apiBuiltins =
            [ emptyBuiltin "Nil" False,
              emptyBuiltin "bool" False,
              emptyBuiltin "String" True,
              emptyBuiltin "Vector2" False,
              emptyBuiltin "Array" True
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

    moduleOf letter =
      either error id (renderBuiltins functions) !! (fromEnum letter - fromEnum 'A')

    functions =
      fixture
        { apiBuiltins =
            [ (emptyBuiltin "int" False)
                { builtinConstructors = [Constructor 0 []],
                  builtinOperators =
                    [ Operator "unary-" Nothing "int",
                      Operator "==" (Just "int") "bool",
                      Operator "==" (Just "Variant") "bool",
                      Operator "==" (Just "Vector2") "bool"
                    ]
                },
              (emptyBuiltin "Vector2" False)
                { builtinMethods = [Method "length" 11 [] (Just "float") False False],
                  builtinOperators = [Operator "==" (Just "Variant") "bool"],
                  builtinIndexed = Just "float"
                },
              (emptyBuiltin "Array" True)
                { builtinMethods = [Method "call" 12 ["int"] Nothing False True],
                  builtinConstructors = [Constructor 0 []],
                  builtinIndexed = Just "int"
                }
            ],
          apiVariantTypes =
            [("TYPE_INT", 2), ("TYPE_VECTOR2", 5), ("TYPE_ARRAY", 28)],
          apiOperators = [("OP_EQUAL", 0), ("OP_NEGATE", 10)]
        }
