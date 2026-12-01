{-# LANGUAGE OverloadedStrings #-}

-- | Generator of the bindings, driven by @extension_api.json@. It runs as a
-- build hook of @gdext@ (see @SetupHooks.hs@).
--
-- The memory layouts are those of the @float_64@ build configuration.
module Codegen
  ( Api (..),
    Builtin (..),
    Method (..),
    Constructor (..),
    Operator (..),
    Field (..),
    Constant (..),
    emptyBuiltin,
    Member (..),
    generate,
    generatedModules,
    renderTypes,
    renderVariant,
    renderBuiltins,
    fieldPrefix,
  )
where

import Data.Aeson
  ( FromJSON (..),
    Key,
    Object,
    eitherDecodeFileStrict',
    withObject,
    (.!=),
    (.:),
    (.:?),
  )
import Data.Aeson.Types (Parser)
import Data.Char (isUpper, toLower, toUpper)
import Data.List (intercalate, nub, sortOn, (\\))
import Data.List.NonEmpty (NonEmpty (..), toList)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath (takeDirectory, (</>))

-- | The parts of @extension_api.json@ which the generator reads.
data Api = Api
  { apiVersion :: String,
    apiPrecision :: String,
    -- | Size in bytes of every built-in type
    apiSizes :: [(String, Int)],
    -- | Members of the built-in types which have a fixed layout
    apiLayouts :: [(String, [Member])],
    apiBuiltins :: [Builtin],
    -- | The values of the @Variant.Type@ enum
    apiVariantTypes :: [(String, Int)],
    -- | The values of the @Variant.Operator@ enum
    apiOperators :: [(String, Int)]
  }

data Member = Member
  { memberName :: String,
    memberOffset :: Int,
    -- | @float@, @int32@ or the name of another type with a fixed layout
    memberMeta :: String
  }

data Builtin = Builtin
  { builtinName :: String,
    builtinHasDestructor :: Bool,
    builtinMethods :: [Method],
    builtinConstructors :: [Constructor],
    builtinOperators :: [Operator],
    builtinMembers :: [Field],
    builtinConstants :: [Constant],
    -- | The type of an element, if the type can be indexed
    builtinIndexed :: Maybe String,
    -- | Whether the type is accessed by keys
    builtinKeyed :: Bool
  }

-- | A built-in type without any functions.
emptyBuiltin :: String -> Bool -> Builtin
emptyBuiltin name hasDestructor =
  Builtin name hasDestructor [] [] [] [] [] Nothing False

data Method = Method
  { methodName :: String,
    methodHash :: Integer,
    methodArguments :: [String],
    -- | Absent for a method which returns nothing
    methodReturn :: Maybe String,
    methodIsStatic :: Bool,
    methodIsVararg :: Bool
  }

data Constructor = Constructor
  { constructorIndex :: Int,
    constructorArguments :: [String]
  }

data Operator = Operator
  { operatorName :: String,
    -- | Absent for a unary operator. @Variant@ stands for @nil@.
    operatorRight :: Maybe String,
    operatorReturn :: String
  }

-- | A member of a built-in type
data Field = Field
  { fieldName :: String,
    fieldType :: String
  }

data Constant = Constant
  { constantName :: String,
    constantType :: String
  }

buildConfiguration :: String
buildConfiguration = "float_64"

instance FromJSON Member where
  parseJSON = withObject "member" $ \o ->
    Member <$> o .: "member" <*> o .: "offset" <*> o .: "meta"

instance FromJSON Builtin where
  parseJSON = withObject "builtin class" $ \o ->
    Builtin
      <$> o .: "name"
      <*> o .: "has_destructor"
      <*> o .:? "methods" .!= []
      <*> o .:? "constructors" .!= []
      <*> o .:? "operators" .!= []
      <*> o .:? "members" .!= []
      <*> o .:? "constants" .!= []
      <*> o .:? "indexing_return_type"
      <*> o .: "is_keyed"

instance FromJSON Method where
  parseJSON = withObject "method" $ \o ->
    Method
      <$> o .: "name"
      <*> o .: "hash"
      <*> argumentTypes o
      <*> o .:? "return_type"
      <*> o .: "is_static"
      <*> o .: "is_vararg"

instance FromJSON Constructor where
  parseJSON = withObject "constructor" $ \o ->
    Constructor <$> o .: "index" <*> argumentTypes o

instance FromJSON Operator where
  parseJSON = withObject "operator" $ \o ->
    Operator <$> o .: "name" <*> o .:? "right_type" <*> o .: "return_type"

instance FromJSON Field where
  parseJSON = withObject "member of a built-in type" $ \o ->
    Field <$> o .: "name" <*> o .: "type"

instance FromJSON Constant where
  parseJSON = withObject "constant" $ \o ->
    Constant <$> o .: "name" <*> o .: "type"

argumentTypes :: Object -> Parser [String]
argumentTypes o = o .:? "arguments" .!= [] >>= mapM (.: "type")

instance FromJSON Api where
  parseJSON = withObject "extension API" $ \o -> do
    header <- o .: "header"
    sizes <- o .: "builtin_class_sizes" >>= select "sizes"
    layouts <- o .: "builtin_class_member_offsets" >>= select "classes"
    enums <- o .: "global_enums"
    variantTypes <- namedEntry "Variant.Type" enums >>= (.: "values")
    operators <- namedEntry "Variant.Operator" enums >>= (.: "values")
    Api
      <$> header .: "version_full_name"
      <*> header .: "precision"
      <*> mapM (pair "size") sizes
      <*> mapM (pair "members") layouts
      <*> o .: "builtin_classes"
      <*> mapM (pair "value") variantTypes
      <*> mapM (pair "value") operators
    where
      namedEntry :: String -> [Object] -> Parser Object
      namedEntry wanted entries = do
        names <- mapM (.: "name") entries
        maybe (fail ("No enum " ++ wanted)) pure (lookup wanted (zip names entries))

      pair key entry = (,) <$> entry .: "name" <*> entry .: key

-- | The value under the key of the entry which belongs to the build
-- configuration.
select :: (FromJSON a) => Key -> [Object] -> Parser a
select key entries = do
  names <- mapM (.: "build_configuration") entries
  case lookup buildConfiguration (zip names entries) of
    Just entry -> entry .: key
    Nothing -> fail ("No build configuration " ++ buildConfiguration)

-- | The modules written by 'generate', relative to the output directory.
generatedModules :: NonEmpty FilePath
generatedModules =
  ("Godot" </> "Types.hs")
    :| ("Godot" </> "Variant.hs")
    : ["Godot" </> "Builtin" </> [letter] ++ ".hs" | letter <- builtinLetters]

-- | The modules of the functions of built-in types are named after the first
-- letter of the type names.
builtinLetters :: [Char]
builtinLetters = ['A' .. 'Z']

-- | Reads the API dump and writes 'generatedModules' to the directory.
generate :: FilePath -> FilePath -> IO ()
generate apiFile outDir = do
  -- Remove old outputs so that a failed run cannot leave stale files behind.
  mapM_ (removePathForcibly . (outDir </>)) generatedModules
  api <- either fail pure =<< eitherDecodeFileStrict' apiFile
  types <- either fail pure (renderTypes api)
  variant <- either fail pure (renderVariant api)
  builtins <- either fail pure (renderBuiltins api)
  mapM_ (uncurry write) (zip (toList generatedModules) (types : variant : builtins))
  where
    write file contents = do
      createDirectoryIfMissing True (takeDirectory (outDir </> file))
      writeFile (outDir </> file) contents

-- Godot.Types -----------------------------------------------------------------

-- | Built-in types which are converted from and to Haskell types on each call.
convertedTypes :: [String]
convertedTypes = ["String", "StringName", "NodePath"]

-- | Built-in types which are plain Haskell types.
primitiveTypes :: [String]
primitiveTypes = ["Nil", "bool", "int", "float"]

-- | The Haskell name of a built-in type.
typeName :: String -> String
typeName "Array" = "GArray"
typeName name = name

-- | The prefix of the record fields: the type name with its leading capitals
-- lowered, so that @AABB@ becomes @aabb@ and @Vector2@ becomes @vector2@.
fieldPrefix :: String -> String
fieldPrefix name =
  case span isUpper name of
    (capitals@(_ : _ : _), rest@(next : _))
      -- The last capital starts the next word.
      | next `elem` ['a' .. 'z'] ->
          map toLower (init capitals) ++ last capitals : rest
    (capitals, rest) -> map toLower capitals ++ rest

capitalize :: String -> String
capitalize [] = []
capitalize (c : cs) = toUpper c : cs

lookupOr :: String -> String -> [(String, a)] -> Either String a
lookupOr what name = maybe (Left ("No " ++ what ++ " for " ++ name)) Right . lookup name

-- | The number of a built-in type in @Variant.Type@, where for example
-- @PackedVector2Array@ is called @TYPE_PACKED_VECTOR2_ARRAY@.
variantType :: Api -> String -> Either String Int
variantType api name =
  lookupOr "variant type" (map toUpper name) normalized
  where
    normalized =
      [(filter (/= '_') (drop (length ("TYPE_" :: String)) key), value) | (key, value) <- apiVariantTypes api]

-- | Renders the module with every type used by the bindings.
renderTypes :: Api -> Either String String
renderTypes api = do
  if apiPrecision api == "single"
    then Right ()
    else Left ("Unsupported precision: " ++ apiPrecision api)
  records <- mapM (renderRecord api) (apiLayouts api)
  let others =
        [ builtin
        | builtin <- apiBuiltins api,
          let name = builtinName builtin,
          name `notElem` primitiveTypes ++ convertedTypes,
          name `notElem` map fst (apiLayouts api)
        ]
      owned = filter builtinHasDestructor others
      plain = filter (not . builtinHasDestructor) others
  opaques <- mapM (renderOpaque api . builtinName) owned
  values <- mapM (renderPlain api . builtinName) plain
  let exports =
        ["Object (..)", "borrowedObject", "withObject", "Opaque (..)"]
          ++ [name ++ " (..)" | (name, _) <- apiLayouts api]
          ++ [typeName (builtinName b) ++ " (..)" | b <- plain]
          ++ [typeName (builtinName b) ++ " (..)" | b <- owned]
  Right . unlines $
    [ "{-# LANGUAGE GeneralizedNewtypeDeriving #-}",
      "{-# OPTIONS_GHC -Wno-unused-imports #-}",
      "",
      "-- | Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
      "-- Do not edit.",
      "module Godot.Types",
      "  ( " ++ intercalate ",\n    " exports,
      "  )",
      "where",
      "",
      "import Data.Int (Int32)",
      "import Data.Proxy (Proxy)",
      "import Data.Word (Word64)",
      "import Foreign.C.Types (CInt)",
      "import Foreign.Ptr (Ptr)",
      "import Foreign.Storable (Storable (..))",
      "import Godot.Handle (Handle, withHandle)",
      ""
    ]
      ++ objectDeclarations
      ++ concat records
      ++ concat values
      ++ opaqueClass
      ++ concat opaques

objectDeclarations :: [String]
objectDeclarations =
  [ "-- | An engine object. For a @RefCounted@ object it can also hold the",
    "-- reference, which is given back once the value is no longer used.",
    "data Object = Object !(Ptr ()) !(Maybe Handle)",
    "",
    "-- | An object whose lifetime is managed elsewhere.",
    "borrowedObject :: Ptr () -> Object",
    "borrowedObject pointer = Object pointer Nothing",
    "",
    "-- | Gives access to the object, whose reference is held until the action",
    "-- returns.",
    "withObject :: Object -> (Ptr () -> IO r) -> IO r",
    "withObject (Object pointer Nothing) action = action pointer",
    "withObject (Object pointer (Just handle)) action =",
    "  withHandle handle (\\_ -> action pointer)",
    ""
  ]

-- | A type with a fixed layout: a record with a 'Storable' instance.
renderRecord :: Api -> (String, [Member]) -> Either String [String]
renderRecord api (name, unordered) = do
  let members = sortOn memberOffset unordered
  size <- lookupOr "size" name (apiSizes api)
  fields <- mapM field members
  sizes <- mapM (memberSize . memberMeta) members
  let offsets = scanl (+) 0 sizes
  if map memberOffset members == init offsets && last offsets == size
    then Right ()
    else Left ("The members of " ++ name ++ " do not fill it")
  let haskell = typeName name
      variables = ["a" ++ show i | i <- [1 .. length members]]
      peeks = ["peekByteOff p " ++ show (memberOffset m) | m <- members]
      pokes =
        [ "    pokeByteOff p " ++ show (memberOffset m) ++ " " ++ v
        | (m, v) <- zip members variables
        ]
  Right $
    [ "data " ++ haskell ++ " = " ++ haskell,
      "  { " ++ intercalate ",\n    " fields,
      "  }",
      "  deriving (Eq, Show)",
      "",
      "instance Storable " ++ haskell ++ " where",
      "  sizeOf _ = " ++ show size,
      "  alignment _ = 4",
      "  peek p = " ++ haskell ++ " <$> " ++ intercalate " <*> " peeks,
      "  poke p (" ++ unwords (haskell : variables) ++ ") = do"
    ]
      ++ pokes
      ++ [""]
  where
    field member = do
      memberHaskell <- memberType (memberMeta member)
      Right (fieldPrefix name ++ capitalize (memberName member) ++ " :: !" ++ memberHaskell)

    memberType "float" = Right "Float"
    memberType "int32" = Right "Int32"
    memberType other
      | other `elem` map fst (apiLayouts api) = Right (typeName other)
      | otherwise = Left ("Unknown member type " ++ other ++ " in " ++ name)

    memberSize "float" = Right 4
    memberSize "int32" = Right 4
    memberSize other = lookupOr "size" other (apiSizes api)

-- | A type without destructor and layout, such as @RID@: an opaque number.
renderPlain :: Api -> String -> Either String [String]
renderPlain api name = do
  size <- lookupOr "size" name (apiSizes api)
  if size == 8
    then Right ()
    else Left ("Unsupported size of " ++ name ++ ": " ++ show size)
  let haskell = typeName name
  Right
    [ "newtype " ++ haskell ++ " = " ++ haskell ++ " Word64",
      "  deriving (Eq, Show, Storable)",
      ""
    ]

opaqueClass :: [String]
opaqueClass =
  [ "-- | A built-in type which only the engine can read, and which has to be",
    "-- destroyed. A value is released once it is no longer used.",
    "class Opaque a where",
    "  -- | The number of the type in @Variant.Type@",
    "  opaqueType :: Proxy a -> CInt",
    "",
    "  -- | Size in bytes",
    "  opaqueSize :: Proxy a -> Int",
    "",
    "  opaqueFromHandle :: Handle -> a",
    "  opaqueHandle :: a -> Handle",
    ""
  ]

renderOpaque :: Api -> String -> Either String [String]
renderOpaque api name = do
  size <- lookupOr "size" name (apiSizes api)
  number <- variantType api name
  let haskell = typeName name
  Right
    [ "newtype " ++ haskell ++ " = " ++ haskell ++ " Handle",
      "",
      "instance Opaque " ++ haskell ++ " where",
      "  opaqueType _ = " ++ show number,
      "  opaqueSize _ = " ++ show size,
      "  opaqueFromHandle = " ++ haskell,
      "  opaqueHandle (" ++ haskell ++ " handle) = handle",
      ""
    ]

-- Godot.Variant ---------------------------------------------------------------

-- | How the module handles the values of one type of @Variant.Type@.
data Alternative = Alternative
  { alternativeNumber :: Int,
    -- | The name of the constructor of @Variant@
    alternativeConstructor :: String,
    -- | The Haskell type of the value, if there is one
    alternativePayload :: Maybe String,
    -- | The expression building the Variant from the value @x@
    alternativeWith :: String,
    -- | The action reading the value from @variant@
    alternativePeek :: String
  }

alternative :: Api -> (String, Int) -> Either String Alternative
alternative api (key, number)
  | key == "TYPE_OBJECT" =
      build
        "Object"
        (Just "Object")
        "withObjectVariant ctx x action"
        "VariantObject <$> peekObjectVariant ctx variant"
  | otherwise = do
      builtin <- maybe (Left ("No built-in type for " ++ key)) Right matching
      classify (builtinName builtin) (builtinHasDestructor builtin)
  where
    matching =
      lookup
        (filter (/= '_') (drop (length ("TYPE_" :: String)) key))
        [(map toUpper (builtinName b), b) | b <- apiBuiltins api]

    build suffix payload with peek =
      Right (Alternative number ("Variant" ++ suffix) payload with peek)

    classify name hasDestructor
      | name == "Nil" =
          build name Nothing "withNilVariant ctx action" "pure VariantNil"
      | name == "bool" =
          build
            "Bool"
            (Just "Bool")
            (storable "(fromBool x :: Word8)")
            ("VariantBool . toBool <$> (" ++ peekStorable ++ " :: IO Word8)")
      | name == "int" = byValue "Int" "Int64"
      | name == "float" = byValue "Float" "Double"
      | name `elem` convertedTypes =
          build
            name
            (Just "String")
            ("with" ++ name ++ "Variant ctx x action")
            ("Variant" ++ name ++ " <$> peek" ++ name ++ "Variant ctx variant")
      -- Types with a fixed layout, and plain numbers such as RID
      | name `elem` map fst (apiLayouts api) || not hasDestructor =
          byValue (capitalize name) (typeName name)
      | otherwise =
          build
            (capitalize name)
            (Just (typeName name))
            "withOpaqueVariant ctx x action"
            ("Variant" ++ capitalize name ++ " <$> peekOpaqueVariant ctx variant")

    byValue suffix payload =
      build
        suffix
        (Just payload)
        (storable "x")
        ("Variant" ++ suffix ++ " <$> " ++ peekStorable)

    storable value =
      "withStorableVariant ctx " ++ show number ++ " " ++ value ++ " action"

    peekStorable = "peekStorableVariant ctx " ++ show number ++ " variant"

-- | Renders the module with the sum type of everything a Variant can hold.
renderVariant :: Api -> Either String String
renderVariant api = do
  alternatives <-
    mapM
      (alternative api)
      (sortOn snd [entry | entry@(key, _) <- apiVariantTypes api, key /= "TYPE_MAX"])
  let constructor a =
        unwords (alternativeConstructor a : maybe [] (\t -> ['!' : t]) (alternativePayload a))
      match a =
        unwords (alternativeConstructor a : maybe [] (const ["x"]) (alternativePayload a))
  Right . unlines $
    [ "{-# OPTIONS_GHC -Wno-unused-imports #-}",
      "",
      "-- | Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
      "-- Do not edit.",
      "module Godot.Variant",
      "  ( Variant (..),",
      "    withVariant,",
      "    peekVariant,",
      "    argVariant,",
      "  )",
      "where",
      "",
      "import Data.Int (Int64)",
      "import Data.Word (Word8)",
      "import Foreign.Marshal.Utils (fromBool, toBool)",
      "import Foreign.Ptr (Ptr)",
      "import Godot.Core",
      "",
      "-- | A value of any type of the engine.",
      "data Variant",
      "  = " ++ intercalate "\n  | " (map constructor alternatives),
      "",
      "-- | Builds the Variant of the engine, which lives until the action returns.",
      "withVariant :: Context -> Variant -> (Ptr () -> IO r) -> IO r",
      "withVariant ctx value action =",
      "  case value of"
    ]
      ++ ["    " ++ match a ++ " -> " ++ alternativeWith a | a <- alternatives]
      ++ [ "",
           "-- | Reads a Variant of the engine, which stays owned by the caller.",
           "peekVariant :: Context -> Ptr () -> IO Variant",
           "peekVariant ctx variant = do",
           "  number <- variantTypeOf ctx variant",
           "  case number of"
         ]
      ++ ["    " ++ show (alternativeNumber a) ++ " -> " ++ alternativePeek a | a <- alternatives]
      ++ [ "    _ -> ioError (userError (\"Unknown Variant type \" ++ show number))",
           "",
           "argVariant :: Context -> Variant -> Arg",
           "argVariant ctx value = Arg (\\action -> withVariant ctx value action)"
         ]

-- Godot.Builtin ---------------------------------------------------------------

-- | A generated function. Every one of them takes the context first.
data Function = Function
  { functionName :: String,
    -- | The names and types of the other parameters
    functionParameters :: [(String, String)],
    functionResult :: String,
    functionBody :: String
  }

-- | How a value of a type appears in the generated code.
data Kind
  = -- | @bool@
    Boolean
  | -- | Held by value in memory: numbers, fixed layouts and @RID@
    ByValue String
  | -- | @String@, @StringName@ or @NodePath@
    Text String
  | AnyValue
  | EngineObject
  | -- | An opaque type, with its Haskell name
    Owned String

kindOf :: Api -> String -> Either String Kind
kindOf api name
  | name == "bool" = Right Boolean
  | name == "int" = Right (ByValue "Int64")
  | name == "float" = Right (ByValue "Double")
  | name `elem` convertedTypes = Right (Text name)
  | name == "Variant" = Right AnyValue
  | name == "Object" = Right EngineObject
  | otherwise =
      case [b | b <- apiBuiltins api, builtinName b == name] of
        builtin : _
          | name `elem` map fst (apiLayouts api) || not (builtinHasDestructor builtin) ->
              Right (ByValue (typeName name))
          | otherwise -> Right (Owned (typeName name))
        [] -> Left ("Unknown type " ++ name)

haskellType :: Kind -> String
haskellType Boolean = "Bool"
haskellType (ByValue name) = name
haskellType (Text _) = "String"
haskellType AnyValue = "Variant"
haskellType EngineObject = "Object"
haskellType (Owned name) = name

-- | The expression which passes the variable as an argument.
argumentOf :: Kind -> String -> String
argumentOf kind variable =
  case kind of
    Boolean -> "C.argBool " ++ variable
    ByValue _ -> "C.argStorable " ++ variable
    Text "StringName" -> "C.argTemporaryStringName ctx " ++ variable
    Text name -> "C.arg" ++ name ++ " ctx " ++ variable
    AnyValue -> "V.argVariant ctx " ++ variable
    EngineObject -> "C.argObject " ++ variable
    Owned _ -> "C.argOpaque " ++ variable

-- | Whether the engine builds the result or assigns it to an existing value.
data Destination = Assigned | Constructed

resultOf :: Destination -> Maybe Kind -> String -> String
resultOf destination kind call = reader ++ " (" ++ call ++ ")"
  where
    reader = case kind of
      Nothing -> "S.noResult"
      Just Boolean -> "S.resultBool"
      Just (ByValue _) -> "S.resultStorable"
      Just (Text name) -> case destination of
        Assigned -> "S.result" ++ name ++ " ctx"
        Constructed -> "S.constructed" ++ name ++ " ctx"
      Just AnyValue -> "S.resultVariant ctx"
      Just EngineObject -> "S.resultObject ctx"
      Just (Owned _) -> case destination of
        Assigned -> "S.resultOpaque ctx"
        Constructed -> "S.constructedOpaque ctx"

-- | Splits the name at underscores and capitalizes every part.
camelCase :: String -> String
camelCase text =
  case break (== '_') text of
    (part, []) -> capitalize part
    (part, _ : rest) -> capitalize part ++ camelCase rest

-- | The symbol of an operator, its name in @Variant.Operator@ and the name used
-- in Haskell.
operatorSymbols :: [(String, (String, String))]
operatorSymbols =
  [ ("==", ("OP_EQUAL", "Eq")),
    ("!=", ("OP_NOT_EQUAL", "Ne")),
    ("<", ("OP_LESS", "Lt")),
    ("<=", ("OP_LESS_EQUAL", "Le")),
    (">", ("OP_GREATER", "Gt")),
    (">=", ("OP_GREATER_EQUAL", "Ge")),
    ("+", ("OP_ADD", "Add")),
    ("-", ("OP_SUBTRACT", "Sub")),
    ("*", ("OP_MULTIPLY", "Mul")),
    ("/", ("OP_DIVIDE", "Div")),
    ("unary-", ("OP_NEGATE", "Neg")),
    ("unary+", ("OP_POSITIVE", "Pos")),
    ("%", ("OP_MODULE", "Mod")),
    ("**", ("OP_POWER", "Pow")),
    ("<<", ("OP_SHIFT_LEFT", "Shl")),
    (">>", ("OP_SHIFT_RIGHT", "Shr")),
    ("&", ("OP_BIT_AND", "BitAnd")),
    ("|", ("OP_BIT_OR", "BitOr")),
    ("^", ("OP_BIT_XOR", "BitXor")),
    ("~", ("OP_BIT_NEGATE", "BitNot")),
    ("and", ("OP_AND", "And")),
    ("or", ("OP_OR", "Or")),
    ("xor", ("OP_XOR", "Xor")),
    ("not", ("OP_NOT", "Not")),
    ("in", ("OP_IN", "In"))
  ]

-- | The functions of one built-in type. Haskell has the numbers and booleans
-- already, so of the primitive types only the operators whose other operand is
-- not primitive are generated. (@Variant@ as the type of that operand stands for
-- @nil@, which is primitive.)
builtinFunctions :: Api -> Builtin -> Either String [Function]
builtinFunctions api builtin
  | name `elem` primitiveTypes =
      mapM operatorFunction (filter (otherOperand . operatorRight) (builtinOperators builtin))
  | otherwise = do
      number <- variantType api name
      concat
        <$> sequence
          [ mapM (methodFunction number) (builtinMethods builtin),
            mapM (constructorFunction number) (builtinConstructors builtin),
            mapM operatorFunction (builtinOperators builtin),
            concat <$> mapM (memberFunctions number) (builtinMembers builtin),
            mapM (constantFunction number) (builtinConstants builtin),
            accessFunctions number
          ]
  where
    name = builtinName builtin
    prefix = fieldPrefix name

    otherOperand = maybe False (`notElem` "Variant" : primitiveTypes)

    -- The first parameter of the functions which work on a value of the type
    selfParameter = do
      kind <- kindOf api name
      pure (("self", haskellType kind), argumentOf kind "self")

    parameters types = do
      kinds <- mapM (kindOf api) types
      let variables = ["a" ++ show i | i <- [0 :: Int ..]]
      pure
        ( zip variables (map haskellType kinds),
          zipWith argumentOf kinds variables
        )

    list items = "[" ++ intercalate ", " items ++ "]"

    methodFunction number m = do
      (typed, arguments) <- parameters (methodArguments m)
      result <- mapM (kindOf api) (methodReturn m)
      (self, selfExpression) <-
        if methodIsStatic m
          then pure ([], "Nothing")
          else do
            (parameter, argument) <- selfParameter
            pure ([parameter], "(Just (" ++ argument ++ "))")
      -- A method with a variable number of arguments takes all of them as
      -- Variants, the fixed ones included.
      let fixed =
            [ "V.Variant" ++ capitalize t ++ " " ++ variable
            | (t, (variable, _)) <- zip (methodArguments m) typed
            ]
          variants
            | null fixed = "rest"
            | otherwise = "(" ++ list fixed ++ " ++ rest)"
          passed
            | methodIsVararg m = "(map (V.argVariant ctx) " ++ variants ++ ")"
            | otherwise = list arguments
          extra = [("rest", "[Variant]") | methodIsVararg m]
          call =
            unwords
              [ "S.method ctx",
                show number,
                show (methodName m),
                show (methodHash m),
                selfExpression,
                passed
              ]
      pure
        ( Function
            (prefix ++ camelCase (methodName m))
            (self ++ typed ++ extra)
            (maybe "()" haskellType result)
            (resultOf Assigned result call)
        )

    constructorFunction number c = do
      (typed, arguments) <- parameters (constructorArguments c)
      result <- kindOf api name
      let call =
            unwords
              ["S.constructor ctx", show number, show (constructorIndex c), list arguments]
      pure
        ( Function
            (prefix ++ "New" ++ concatMap capitalize (constructorArguments c))
            typed
            (haskellType result)
            (resultOf Constructed (Just result) call)
        )

    operatorFunction o = do
      (enumName, haskellName) <-
        lookupOr "name of the operator" (operatorName o) operatorSymbols
      number <- lookupOr "number of the operator" enumName (apiOperators api)
      leftType <- variantType api name
      result <- kindOf api (operatorReturn o)
      (left, leftExpression) <-
        if name == "Nil"
          then pure ([], "S.nilArg")
          else do
            (parameter, argument) <- selfParameter
            pure ([parameter], "(" ++ argument ++ ")")
      (right, rightType, rightExpression, suffix) <-
        case operatorRight o of
          Nothing -> pure ([], 0, "Nothing", "")
          Just "Variant" -> pure ([], 0, "(Just S.nilArg)", "Nil")
          Just other -> do
            kind <- kindOf api other
            otherType <- variantType api other
            pure
              ( [("right", haskellType kind)],
                otherType,
                "(Just (" ++ argumentOf kind "right" ++ "))",
                capitalize other
              )
      let call =
            unwords
              [ "S.operator ctx",
                show number,
                show leftType,
                show rightType,
                leftExpression,
                rightExpression
              ]
      pure
        ( Function
            (prefix ++ "Op" ++ haskellName ++ suffix)
            (left ++ right)
            (haskellType result)
            (resultOf Assigned (Just result) call)
        )

    memberFunctions number field = do
      (self, selfExpression) <- selfParameter
      kind <- kindOf api (fieldType field)
      if name `elem` map fst (apiLayouts api)
        then pure ()
        else Left ("A member of a type without fixed layout: " ++ name)
      let member = show (fieldName field)
          get =
            unwords ["S.getter ctx", show number, member, "(" ++ selfExpression ++ ")"]
          set =
            unwords
              [ "S.updateStorable self (\\base -> S.setter ctx",
                show number,
                member,
                "base",
                "(" ++ argumentOf kind "value" ++ "))"
              ]
      pure
        [ Function
            (prefix ++ "Member" ++ camelCase (fieldName field))
            [self]
            (haskellType kind)
            (resultOf Assigned (Just kind) get),
          Function
            (prefix ++ "SetMember" ++ camelCase (fieldName field))
            [self, ("value", haskellType kind)]
            (snd self)
            set
        ]

    constantFunction number c = do
      kind <- kindOf api (constantType c)
      typeNumber <- variantType api (constantType c)
      case kind of
        ByValue _ -> pure ()
        _ -> Left ("A constant of an unsupported type: " ++ constantName c)
      pure
        ( Function
            (prefix ++ "Constant" ++ camelCase (map toLower (constantName c)))
            []
            (haskellType kind)
            ( unwords
                [ "S.constant ctx",
                  show number,
                  show (constantName c),
                  "(C.peekStorableVariant ctx " ++ show typeNumber ++ ")"
                ]
            )
        )

    -- A keyed type is not accessed by index.
    accessFunctions number =
      case builtinIndexed builtin of
        Nothing -> pure []
        Just element
          | builtinKeyed builtin -> keyedFunctions number element
          | otherwise -> indexedFunctions number element

    indexedFunctions number element = do
      (self, selfExpression) <- selfParameter
      own <- kindOf api name
      kind <- kindOf api element
      let index = ("index", "Int64")
          get =
            unwords ["S.indexedGet ctx", show number, "(" ++ selfExpression ++ ")", "index"]
          set =
            unwords
              [ "S.indexedSet ctx",
                show number,
                "base index",
                "(" ++ argumentOf kind "value" ++ ")"
              ]
          changing = "(\\base -> " ++ set ++ ")"
      -- An opaque value changes in place. The others are copied.
      (setResult, setBody) <- case own of
        ByValue t -> pure (t, "S.updateStorable self " ++ changing)
        Text "String" -> pure ("String", "S.updateString ctx self " ++ changing)
        Owned _ -> pure ("()", "C.withArg (" ++ selfExpression ++ ") " ++ changing)
        _ -> Left ("Cannot set an element of " ++ name)
      pure
        [ Function
            (prefix ++ "GetIndexed")
            [self, index]
            (haskellType kind)
            (resultOf Assigned (Just kind) get),
          Function
            (prefix ++ "SetIndexed")
            [self, index, ("value", haskellType kind)]
            setResult
            setBody
        ]

    keyedFunctions number element = do
      (self, selfExpression) <- selfParameter
      kind <- kindOf api element
      let key = ("key", "Variant")
          keyExpression = "(V.argVariant ctx key)"
          get =
            unwords
              ["S.keyedGet ctx", show number, "(" ++ selfExpression ++ ")", keyExpression]
          set =
            unwords
              [ "C.withArg (" ++ selfExpression ++ ") (\\base -> S.keyedSet ctx",
                show number,
                "base",
                keyExpression,
                "(" ++ argumentOf kind "value" ++ "))"
              ]
      pure
        [ Function
            (prefix ++ "GetKeyed")
            [self, key]
            (haskellType kind)
            (resultOf Assigned (Just kind) get),
          Function (prefix ++ "SetKeyed") [self, key, ("value", haskellType kind)] "()" set
        ]

renderFunction :: Function -> [String]
renderFunction f =
  [ functionName f
      ++ " :: "
      ++ intercalate
        " -> "
        ("Context" : map snd (functionParameters f) ++ ["IO " ++ functionResult f]),
    unwords (functionName f : "ctx" : map fst (functionParameters f)) ++ " =",
    "  " ++ functionBody f,
    ""
  ]

-- | Renders the modules with the functions of the built-in types, one for each
-- of 'builtinLetters'.
renderBuiltins :: Api -> Either String [String]
renderBuiltins api = do
  grouped <- mapM (\b -> (,) b <$> builtinFunctions api b) (apiBuiltins api)
  let names = [functionName f | (_, functions) <- grouped, f <- functions]
  case nub (names \\ nub names) of
    [] -> Right ()
    duplicates -> Left ("Functions with the same name: " ++ unwords duplicates)
  Right
    [ renderBuiltinModule
        api
        letter
        [f | (b, functions) <- grouped, startsWith letter (builtinName b), f <- functions]
    | letter <- builtinLetters
    ]
  where
    startsWith letter = (== [letter]) . map toUpper . take 1

renderBuiltinModule :: Api -> Char -> [Function] -> String
renderBuiltinModule api letter functions =
  unlines $
    [ "{-# OPTIONS_GHC -Wno-unused-imports #-}",
      "",
      "-- | Functions of the built-in types whose names start with " ++ [letter] ++ ".",
      "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
      "-- Do not edit."
    ]
      ++ if null functions
        then ["module " ++ name ++ " () where"]
        else
          [ "module " ++ name,
            "  ( " ++ intercalate ",\n    " (map functionName functions),
            "  )",
            "where",
            "",
            "import Data.Int (Int64)",
            "import Godot.Core (Context)",
            "import qualified Godot.Core as C",
            "import qualified Godot.Support as S",
            -- Only the types: their fields could clash with the functions.
            "import Godot.Types (" ++ intercalate ", " types ++ ")",
            "import Godot.Variant (Variant)",
            "import qualified Godot.Variant as V",
            ""
          ]
            ++ concatMap renderFunction functions
  where
    name = "Godot.Builtin." ++ [letter]
    types =
      "Object"
        : [ typeName (builtinName b)
          | b <- apiBuiltins api,
            builtinName b `notElem` primitiveTypes ++ convertedTypes
          ]
