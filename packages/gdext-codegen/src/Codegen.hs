{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Generator of the bindings, driven by @extension_api.json@. It runs as a
-- build hook of @gdext@ (see "GdextHooks").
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
    Enumeration (..),
    renderEnums,
    enumTypeName,
    enumConstructors,
    emptyBuiltin,
    Member (..),
    generate,
    generatedModules,
    generatorSource,
    renderTypes,
    renderVariant,
    renderBuiltins,
    Class (..),
    Utility (..),
    renderClasses,
    renderUtility,
    renderClassTags,
    renderSingletons,
    renderVirtuals,
    renderApi,
    renderSignals,
    SignalSpec (..),
    renderClassTypes,
    renderEngineClasses,
    renderKinds,
    fieldPrefix,
  )
where

import Control.Monad (filterM, zipWithM)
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
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser)
import Data.Char (isUpper, toLower, toUpper)
import Data.List (group, intercalate, isInfixOf, isPrefixOf, nub, sort, sortOn, stripPrefix)
import Data.List.NonEmpty (NonEmpty (..), toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Documentation (comment)
import qualified Language.Haskell.TH.Syntax as TH
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath (isPathSeparator, takeDirectory, (</>))
import System.IO (IOMode (..), hPutStr, hSetEncoding, utf8, withFile)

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
    apiOperators :: [(String, Int)],
    apiClasses :: [Class],
    apiUtilities :: [Method],
    -- | The names of the singletons and of their classes
    apiSingletons :: [(String, String)],
    -- | The enumerations and bit fields, global ones and those of classes and
    -- built-in types
    apiEnums :: [Enumeration],
    -- | The descriptions of the dump, in the markup of the engine, under the
    -- keys of 'commentFor'
    apiDocs :: Map.Map [String] String,
    -- | The signals of the classes
    apiSignals :: [SignalSpec]
  }

-- | A signal of a class.
data SignalSpec = SignalSpec
  { signalOwner :: String,
    signalOfEngine :: String,
    signalArguments :: [String]
  }

-- | An enumeration or a bit field of the engine.
data Enumeration = Enumeration
  { -- | The name as the types of arguments spell it, such as @Node.InternalMode@
    enumName :: String,
    enumIsBitfield :: Bool,
    -- | The names and the numbers of the values
    enumValues :: [(String, Integer)]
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

instance FromJSON Enumeration where
  parseJSON = withObject "enum" $ \o ->
    Enumeration
      <$> o .: "name"
      <*> o .:? "is_bitfield" .!= False
      <*> (o .: "values" >>= mapM (\v -> (,) <$> v .: "name" <*> v .: "value"))

-- | The enumerations of a class or built-in type, named with it.
newtype Owner = Owner [Enumeration]

instance FromJSON Owner where
  parseJSON = withObject "class" $ \o -> do
    owner <- o .: "name"
    own <- o .:? "enums" .!= []
    pure (Owner [e {enumName = owner ++ "." ++ enumName e} | e <- own])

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

-- | A class of the engine
data Class = Class
  { className :: String,
    classIsRefCounted :: Bool,
    classIsInstantiable :: Bool,
    -- | The methods which can be called, which excludes the virtual ones
    classMethods :: [Method],
    -- | The class it is derived from, which only @Object@ does not have
    classInherits :: Maybe String,
    -- | The methods which a derived class can implement
    classVirtuals :: [Method]
  }

instance FromJSON Class where
  parseJSON = withObject "class" $ \o -> do
    methods <- o .:? "methods" .!= []
    Class
      <$> o .: "name"
      <*> o .: "is_refcounted"
      <*> o .: "is_instantiable"
      <*> (mapM classMethod =<< filterM isCallable methods)
      <*> o .:? "inherits"
      <*> (mapM classMethod =<< filterM isVirtual methods)
    where
      isCallable method = not <$> isVirtual method
      isVirtual method = method .: "is_virtual"

      classMethod method =
        Method
          <$> method .: "name"
          <*> method .: "hash"
          <*> argumentTypes method
          <*> (method .:? "return_value" >>= traverse spelledType)
          <*> method .: "is_static"
          <*> method .: "is_vararg"

-- | A utility function, which is read like a static method.
newtype Utility = Utility Method

instance FromJSON Utility where
  parseJSON = withObject "utility function" $ \o ->
    fmap Utility $
      Method
        <$> o .: "name"
        <*> o .: "hash"
        <*> argumentTypes o
        <*> o .:? "return_type"
        <*> pure True
        <*> o .: "is_vararg"

argumentTypes :: Object -> Parser [String]
argumentTypes o = o .:? "arguments" .!= [] >>= mapM spelledType

-- | The type of an argument or a result, as 'kindOf' reads it. The dump marks
-- the objects which must not be null.
spelledType :: Object -> Parser String
spelledType o = do
  name <- o .: "type"
  meta <- o .:? "meta"
  pure (if meta == Just ("required" :: String) then requiredPrefix ++ name else name)

-- | What 'spelledType' puts before the type of an object which must not be null.
requiredPrefix :: String
requiredPrefix = "required::"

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
      <*> o .: "classes"
      <*> (map (\(Utility function) -> function) <$> o .: "utility_functions")
      <*> (mapM (pair "type") =<< o .: "singletons")
      <*> ( do
              global <- o .: "global_enums" >>= mapM (parseJSON . Aeson.Object)
              builtins <- o .: "builtin_classes"
              classes <- o .: "classes"
              pure (global ++ concat [own | Owner own <- builtins ++ classes])
          )
      <*> documentation o
      <*> allSignals o
    where
      namedEntry :: String -> [Object] -> Parser Object
      namedEntry wanted entries = do
        names <- mapM (.: "name") entries
        maybe (fail ("No enum " ++ wanted)) pure (lookup wanted (zip names entries))

      pair key entry = (,) <$> entry .: "name" <*> entry .: key

allSignals :: Object -> Parser [SignalSpec]
allSignals o = do
  classes <- o .: "classes" :: Parser [Object]
  concat <$> mapM signals classes

-- | The signals of the class.
signals :: Object -> Parser [SignalSpec]
signals cls = do
  name <- cls .: "name"
  own <- cls .:? "signals" .!= []
  mapM (\signal -> SignalSpec name <$> signal .: "name" <*> argumentTypes signal) own

-- | The descriptions of the dump which say something, under the kind of what
-- they describe and its names.
documentation :: Object -> Parser (Map.Map [String] String)
documentation o = do
  classes <- o .: "classes" >>= mapM ofClass
  builtins <- o .: "builtin_classes" >>= mapM ofBuiltin
  utilities <- every o "utility_functions" (entry ["utility"])
  global <- o .: "global_enums" >>= mapM (ofEnum "")
  pure (Map.fromList (concatMap (filter (not . null . snd)) (classes ++ builtins ++ utilities : global)))
  where
    ofClass :: Object -> Parser [([String], String)]
    ofClass cls = do
      name <- cls .: "name"
      own <- ofType "class" name cls
      methods <- every cls "methods" (entry ["method", name])
      own' <- every cls "signals" (entry ["signal", name])
      enums <- every cls "enums" (ofEnum (name ++ "."))
      pure (own ++ methods ++ own' ++ enums)

    ofBuiltin :: Object -> Parser [([String], String)]
    ofBuiltin builtin = do
      name <- builtin .: "name"
      own <- ofType "builtin" name builtin
      methods <- every builtin "methods" (entry ["builtin method", name])
      members <- every builtin "members" (entry ["member", name])
      constants <- every builtin "constants" (entry ["constant", name])
      constructors <- every builtin "constructors" $ \c -> do
        index <- c .: "index" :: Parser Int
        text <- c .:? "description" .!= ""
        pure [(["constructor", name, show index], text)]
      enums <- every builtin "enums" (ofEnum (name ++ "."))
      pure (own ++ methods ++ members ++ constants ++ constructors ++ enums)

    -- A class or built-in type is described briefly and then at length.
    ofType kind name entries = do
      brief <- entries .:? "brief_description" .!= ""
      long <- entries .:? "description" .!= ""
      pure [([kind, name], intercalate "\n" (filter (not . null) [brief, long]))]

    ofEnum owner enum = do
      name <- enum .: "name"
      every enum "values" (entry ["value", owner ++ name])

    entry key described' = do
      name <- described' .: "name"
      text <- described' .:? "description" .!= ""
      pure [(key ++ [name], text)]

    every :: Object -> Key -> (Object -> Parser [([String], String)]) -> Parser [([String], String)]
    every entries key read' = entries .:? key .!= [] >>= fmap concat . mapM read'

-- | The Haddock comment for what 'apiDocs' has under the key, if anything.
commentFor :: Api -> [String] -> [String]
commentFor api key = maybe [] (comment isType) (Map.lookup key (apiDocs api))
  where
    isType name =
      name `elem` ["bool", "int", "float", "Variant", "@GlobalScope", "@GDScript"]
        || any (\kind -> Map.member [kind, name] (apiDocs api)) ["class", "builtin"]

-- | The value under the key of the entry which belongs to the build
-- configuration.
select :: (FromJSON a) => Key -> [Object] -> Parser a
select key entries = do
  names <- mapM (.: "build_configuration") entries
  case lookup buildConfiguration (zip names entries) of
    Just entry -> entry .: key
    Nothing -> fail ("No build configuration " ++ buildConfiguration)

-- | The source of this module and of "Documentation", as it was compiled. The
-- build hooks of @gdext@ tell a changed generator by it, so the source of any
-- other module which affects the output of 'generate' has to be added.
generatorSource :: String
generatorSource =
  $( do
       -- The path by which GHC reads this module, whatever the working directory
       -- is, e.g. of HLS.
       path <- TH.loc_filename <$> TH.location
       let paths = [path, takeDirectory path </> "Documentation.hs"]
       mapM_ TH.addDependentFile paths
       TH.runIO (concat <$> mapM readFile paths) >>= TH.lift
   )

-- | The modules written by 'generate', relative to the output directory.
generatedModules :: NonEmpty FilePath
generatedModules =
  ("Godot" </> "Types.hs")
    :| ("Godot" </> "Variant.hs")
    : [ "Godot" </> parent </> [letter] ++ ".hs"
      | parent <- ["Builtin", "Classes"],
        letter <- letters
      ]
    ++ ["Godot" </> "Utility.hs"]
    ++ ["Godot" </> "Enums" </> [letter] ++ ".hs" | letter <- letters]
    ++ ["Godot" </> "ClassTags.hs", "Godot" </> "Singletons.hs"]
    ++ ["Godot" </> "Virtuals" </> [letter] ++ ".hs" | letter <- letters]
    ++ ["Godot" </> "ClassTypes.hs", "Godot" </> "EngineClasses.hs"]
    ++ ["Godot" </> "Kinds" </> [letter] ++ ".hs" | letter <- letters]
    ++ ["Godot" </> "Signals" </> [letter] ++ ".hs" | letter <- letters]
    ++ [apiModule]

-- | The module which re-exports every other one of 'generatedModules'.
apiModule :: FilePath
apiModule = "Godot" </> "Api.hs"

-- | The modules of the functions of built-in types and classes are named after
-- the first letters of the names of those.
letters :: [Char]
letters = ['A' .. 'Z']

-- | Reads the API dump and writes 'generatedModules' to the directory.
generate :: FilePath -> FilePath -> IO ()
generate apiFile outDir = do
  -- Remove old outputs so that a failed run cannot leave stale files behind.
  mapM_ (removePathForcibly . (outDir </>)) generatedModules
  api <- either fail pure =<< eitherDecodeFileStrict' apiFile
  contents <- either fail pure (renderBindings api)
  mapM_ (uncurry write) (zip (toList generatedModules) contents)
  where
    write file contents = do
      createDirectoryIfMissing True (takeDirectory (outDir </> file))
      -- The descriptions are not ASCII, whatever the locale is.
      withFile (outDir </> file) WriteMode $ \handle -> do
        hSetEncoding handle utf8
        hPutStr handle contents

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
        ["Obj", "ObjectTag", "Object", "borrowedObject", "withObject", "Opaque (..)"]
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
      "import Godot.Object.Internal (Obj, Object, ObjectTag, borrowedObject, withObject)",
      ""
    ]
      ++ concat records
      ++ concat values
      ++ opaqueClass
      ++ concat opaques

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
    commentFor api ["builtin", name]
      ++ [ "data " ++ haskell ++ " = " ++ haskell,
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
      let declaration = fieldPrefix name ++ capitalize (memberName member) ++ " :: !" ++ memberHaskell
      Right (intercalate "\n    " (commentFor api ["member", name, memberName member] ++ [declaration]))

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
  Right $
    commentFor api ["builtin", name]
      ++ [ "newtype " ++ haskell ++ " = " ++ haskell ++ " Word64",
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
  Right $
    commentFor api ["builtin", name]
      ++ [ "newtype " ++ haskell ++ " = " ++ haskell ++ " Handle",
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
        (Just "(Maybe Object)")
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

-- | A generated function. Every one of them is an action of @GodotM@.
data Function = Function
  { functionName :: String,
    -- | The names and types of the parameters
    functionParameters :: [(String, String)],
    functionResult :: String,
    functionBody :: Body,
    -- | The key of the description in 'apiDocs'
    functionKey :: [String]
  }

-- | The function with the description under the key.
documented :: [String] -> Function -> Function
documented key function = function {functionKey = key}

-- | The right-hand side of a generated function.
data Body
  = -- | An 'IO' expression which uses the context as @ctx@
    InContext String
  | -- | An expression which is an action of @GodotM@ already
    Direct String
  | -- | Like 'InContext', for a method of the class with the name which can be
    -- called on a singleton: its first parameter is a receiver (see
    -- "Godot.Singletons"), and the expression uses its object as @self@
    OnReceiver String String

-- | How a value of a type appears in the generated code.
data Kind
  = -- | @bool@
    Boolean
  | -- | Held by value in memory: numbers, fixed layouts and @RID@
    ByValue String
  | -- | @String@, @StringName@ or @NodePath@
    Text String
  | AnyValue
  | -- | An object of the class with the name
    EngineObject Presence Ownership String
  | RawPointer
  | -- | An enumeration, with its qualified Haskell name
    Enumerated String
  | -- | A combination of the flags of a bit field with the qualified name
    Flagged String
  | -- | An opaque type, with its Haskell name
    Owned String

-- | Whether there can be no object
data Presence = Nullable | Required

-- | What is known about the reference counting of an object
data Ownership = Unknown | Counted | Uncounted

kindOf :: Api -> String -> Either String Kind
kindOf api name
  | name == "bool" = Right Boolean
  | name == "int" = Right (ByValue "Int64")
  | name == "float" = Right (ByValue "Double")
  | name `elem` convertedTypes = Right (Text name)
  | name == "Variant" = Right AnyValue
  | name == "Object" = Right (EngineObject Nullable Unknown name)
  | Just required <- stripPrefix requiredPrefix name =
      case kindOf api required of
        Right (EngineObject _ ownership cls) -> Right (EngineObject Required ownership cls)
        _ -> Left ("A required type which is not an object: " ++ required)
  | '*' `elem` name = Right RawPointer
  | Just enum <- stripPrefix "enum::" name = Enumerated <$> enumReference api enum
  | Just field <- stripPrefix "bitfield::" name = Flagged <$> enumReference api field
  | "typedarray::" `isPrefixOf` name = Right (Owned "GArray")
  | "typeddictionary::" `isPrefixOf` name = Right (Owned "Dictionary")
  | cls : _ <- [c | c <- apiClasses api, className c == name] =
      Right (EngineObject Nullable (if classIsRefCounted cls then Counted else Uncounted) name)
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
haskellType (EngineObject Nullable _ cls) = "(Maybe " ++ objectType cls ++ ")"
haskellType (EngineObject Required _ cls) = objectType cls
haskellType RawPointer = "Ptr ()"
haskellType (Enumerated name) = name
haskellType (Flagged name) = "(E.Flags " ++ name ++ ")"
haskellType (Owned name) = name

-- | The type of an object which is of exactly the class, as far as is known.
objectType :: String -> String
objectType "Object" = "Object"
objectType cls = "O." ++ cls

-- | The type of an object of the class, or of one derived from it, where the
-- variable of the type stands for the derived classes.
derivedType :: Api -> String -> String -> Either String String
derivedType api variable cls = do
  chain <- if cls == "Object" then Right [cls] else ancestry api cls
  Right ("(Obj " ++ classList "O." chain variable ++ ")")

-- | The type of the parameter with the name: for an object, the classes derived
-- from its class are accepted.
parameterType :: Api -> String -> Kind -> Either String String
parameterType api name kind = case kind of
  EngineObject presence _ cls -> do
    derived <- derivedType api ("s_" ++ name) cls
    Right $ case presence of
      Nullable -> "(Maybe " ++ derived ++ ")"
      Required -> derived
  _ -> Right (haskellType kind)

-- | The expression which passes the variable as an argument.
argumentOf :: Kind -> String -> String
argumentOf kind variable =
  case kind of
    Boolean -> "C.argBool " ++ variable
    ByValue _ -> "C.argStorable " ++ variable
    Text "StringName" -> "C.argTemporaryStringName ctx " ++ variable
    Text name -> "C.arg" ++ name ++ " ctx " ++ variable
    AnyValue -> "V.argVariant ctx " ++ variable
    EngineObject Nullable _ _ -> "C.argNullableObject " ++ variable
    EngineObject Required _ _ -> "C.argObject " ++ variable
    RawPointer -> "C.argStorable " ++ variable
    Enumerated _ -> "C.argStorable (E.toRaw " ++ variable ++ ")"
    Flagged _ -> "C.argStorable (E.flagsToRaw " ++ variable ++ ")"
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
      Just (EngineObject _ Unknown _) -> "S.resultObject ctx"
      Just (EngineObject _ Counted _) -> "S.resultOwned ctx"
      Just (EngineObject _ Uncounted _) -> "S.resultBorrowed"
      Just RawPointer -> "S.resultStorable"
      Just (Enumerated _) -> "E.fromRaw <$> S.resultStorable"
      Just (Flagged _) -> "E.flagsFromRaw <$> S.resultStorable"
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

-- | The parameters for arguments of the types, and the expressions passing them.
parametersOf :: Api -> [String] -> Either String ([(String, String)], [String])
parametersOf api types = do
  kinds <- mapM (kindOf api) types
  let variables = ["a" ++ show i | i <- [0 :: Int ..]]
  parameters <- zipWithM (parameterType api) variables kinds
  pure
    ( zip variables parameters,
      zipWith argumentOf kinds variables
    )

list :: [String] -> String
list items = "[" ++ intercalate ", " items ++ "]"

-- | A function with a variable number of arguments takes all of them as
-- Variants, the fixed ones included. Takes the types and the variables of the
-- fixed ones.
variadicArguments :: Api -> [String] -> [String] -> String
variadicArguments api types variables = "(map (V.argVariant ctx) " ++ variants ++ ")"
  where
    fixed = zipWith toVariant types variables
    toVariant "Variant" variable = variable
    toVariant t variable
      | requiredPrefix `isPrefixOf` t = "V.VariantObject (Just (C.unsafeRetypeObject " ++ variable ++ "))"
      | t == "Object" || t `elem` map className (apiClasses api) =
          "V.VariantObject (C.unsafeRetypeObject <$> " ++ variable ++ ")"
    toVariant t variable
      | "enum::" `isPrefixOf` t = "V.VariantInt (E.toRaw " ++ variable ++ ")"
      | "bitfield::" `isPrefixOf` t = "V.VariantInt (E.flagsToRaw " ++ variable ++ ")"
    toVariant t variable = "V.Variant" ++ capitalize t ++ " " ++ variable
    variants
      | null fixed = "rest"
      | otherwise = "(" ++ list fixed ++ " ++ rest)"

-- | A method or utility function. Takes the parameter and the expression for
-- self, if there is one, and the call up to the arguments.
callableFunction ::
  Api -> String -> [(String, String)] -> String -> Method -> Either String Function
callableFunction api name self call m = do
  (typed, arguments) <- parametersOf api (methodArguments m)
  result <- mapM (kindOf api) (methodReturn m)
  let passed
        | methodIsVararg m = variadicArguments api (methodArguments m) (map fst typed)
        | otherwise = list arguments
      extra = [("rest", "[Variant]") | methodIsVararg m]
  pure
    ( Function
        name
        (self ++ typed ++ extra)
        (maybe "()" haskellType result)
        (InContext (checked (resultOf Assigned result (call ++ " " ++ passed))))
        []
    )
  where
    checked expression
      | maybe False (requiredPrefix `isPrefixOf`) (methodReturn m) =
          "C.requireObject " ++ show ("the result of " ++ name) ++ " =<< " ++ expression
      | otherwise = expression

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

    methodFunction number m = do
      (self, selfExpression) <-
        if methodIsStatic m
          then pure ([], "Nothing")
          else do
            (parameter, argument) <- selfParameter
            pure ([parameter], "(Just (" ++ argument ++ "))")
      let call =
            unwords
              [ "S.method ctx",
                show number,
                show (methodName m),
                show (methodHash m),
                selfExpression
              ]
      documented ["builtin method", name, methodName m]
        <$> callableFunction api (prefix ++ camelCase (methodName m)) self call m

    constructorFunction number c = do
      (typed, arguments) <- parametersOf api (constructorArguments c)
      result <- kindOf api name
      let call =
            unwords
              ["S.constructor ctx", show number, show (constructorIndex c), list arguments]
      pure
        ( Function
            (prefix ++ "New" ++ concatMap capitalize (constructorArguments c))
            typed
            (haskellType result)
            (InContext (resultOf Constructed (Just result) call))
            ["constructor", name, show (constructorIndex c)]
        )

    operatorFunction o = do
      (operatorEnum, haskellName) <-
        lookupOr "name of the operator" (operatorName o) operatorSymbols
      number <- lookupOr "number of the operator" operatorEnum (apiOperators api)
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
            rightParameter <- parameterType api "right" kind
            pure
              ( [("right", rightParameter)],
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
            (InContext (resultOf Assigned (Just result) call))
            []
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
            (InContext (resultOf Assigned (Just kind) get))
            ["member", name, fieldName field],
          Function
            (prefix ++ "SetMember" ++ camelCase (fieldName field))
            [self, ("value", haskellType kind)]
            (snd self)
            (InContext set)
            ["member", name, fieldName field]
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
            ( InContext $
                unwords
                  [ "S.constant ctx",
                    show number,
                    show (constantName c),
                    "(C.peekStorableVariant ctx " ++ show typeNumber ++ ")"
                  ]
            )
            ["constant", name, constantName c]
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
            (InContext (resultOf Assigned (Just kind) get))
            [],
          Function
            (prefix ++ "SetIndexed")
            [self, index, ("value", haskellType kind)]
            setResult
            (InContext setBody)
            []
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
            (InContext (resultOf Assigned (Just kind) get))
            [],
          Function (prefix ++ "SetKeyed") [self, key, ("value", haskellType kind)] "()" (InContext set) []
        ]

renderFunction :: Api -> Function -> [String]
renderFunction api f =
  commentFor api (functionKey f)
    ++ [ functionName f
           ++ " :: "
           ++ context
           ++ intercalate
             " -> "
             (map snd (functionParameters f) ++ ["GodotM " ++ functionResult f]),
         unwords (functionName f : parameterNames) ++ " =",
         "  " ++ body,
         ""
       ]
  where
    context = case functionBody f of
      OnReceiver cls _ -> "(R." ++ receiverClass cls ++ " receiver) => "
      _ -> ""

    parameterNames = case functionBody f of
      OnReceiver _ _ -> "receiver" : drop 1 (map fst (functionParameters f))
      _ -> map fst (functionParameters f)

    body = case functionBody f of
      InContext expression -> inContext expression
      Direct expression -> expression
      OnReceiver cls expression ->
        "R." ++ receiverMethod cls ++ " receiver >>= \\self -> " ++ inContext expression

    inContext expression = "C.withContext $ \\ctx -> " ++ expression

-- | Renders the modules with the functions of the built-in types, one for each
-- of 'letters'.
renderBuiltins :: Api -> Either String [String]
renderBuiltins api = do
  grouped <- mapM (\b -> (,) (builtinName b) <$> builtinFunctions api b) (apiBuiltins api)
  distinct (concatMap snd grouped)
  pure (byLetter api "Godot.Builtin" "built-in types" grouped)

-- Godot.Classes and Godot.Utility ---------------------------------------------

-- | The type class of what the methods of the class can be called on.
receiverClass :: String -> String
receiverClass cls = cls ++ "Receiver"

-- | The method of 'receiverClass', which gives the object.
receiverMethod :: String -> String
receiverMethod cls = fieldPrefix cls ++ "Receiver"

-- | The classes whose methods can be called on a singleton: those of the
-- singletons and their ancestors.
receiverClasses :: Api -> Either String [String]
receiverClasses api = nub . concat <$> mapM (ancestry api . snd) (apiSingletons api)

-- | The constructor, the singleton accessor and the methods of one class.
-- Methods with a variable number of arguments are not generated yet.
classFunctions :: Api -> Class -> Either String [Function]
classFunctions api cls = do
  receivers <- receiverClasses api
  methods <-
    mapM
      (methodFunction (name `elem` receivers))
      (filter (not . methodIsVararg) (classMethods cls))
  pure (constructors ++ singletons ++ methods)
  where
    name = className cls

    constructors =
      [ Function ("new" ++ name) [] (objectType name) (Direct ("C.unsafeRetypeObject <$> " ++ construction ++ " " ++ show name)) []
      | classIsInstantiable cls
      ]
    construction
      | classIsRefCounted cls = "C.newRefCounted"
      | otherwise = "C.constructObject"

    singletons =
      [ Function
          (fieldPrefix singleton ++ "Singleton")
          []
          (objectType name)
          (Direct ("C.unsafeRetypeObject <$> C.singletonObject " ++ show singleton))
          []
      | (singleton, singletonClass) <- apiSingletons api,
        singletonClass == name
      ]

    methodFunction onSingleton m = do
      let received = onSingleton && not (methodIsStatic m)
      (self, selfExpression) <-
        if methodIsStatic m
          then pure ([], "Nothing")
          else do
            selfType <- if received then pure "receiver" else derivedType api "s_self" name
            pure ([("self", selfType)], "(Just self)")
      let call =
            unwords
              [ "S.classMethod ctx",
                show name,
                show (methodName m),
                show (methodHash m),
                selfExpression
              ]
      (if received then fmap onReceiver else id)
        ( documented ["method", name, methodName m]
            <$> callableFunction api (fieldPrefix name ++ camelCase (methodName m)) self call m
        )

    onReceiver function = case functionBody function of
      InContext expression -> function {functionBody = OnReceiver name expression}
      _ -> function

utilityFunctions :: Api -> Either String [Function]
utilityFunctions api = mapM function (apiUtilities api)
  where
    function m =
      let call = unwords ["S.utilityFunction ctx", show (methodName m), show (methodHash m)]
       in documented ["utility", methodName m]
            <$> callableFunction api ("gd" ++ camelCase (methodName m)) [] call m

-- | Renders the modules with the functions of the classes, one for each of
-- 'letters'.
renderClasses :: Api -> Either String [String]
renderClasses api = do
  grouped <- mapM (\c -> (,) (className c) <$> classFunctions api c) (apiClasses api)
  distinct (concatMap snd grouped)
  pure (byLetter api "Godot.Classes" "classes" grouped)

renderUtility :: Api -> Either String String
renderUtility api = do
  functions <- utilityFunctions api
  distinct functions
  pure (renderModule api "Godot.Utility" "The utility functions of the engine." functions)

distinct :: [Function] -> Either String ()
distinct = distinctNames . map functionName

distinctNames :: [String] -> Either String ()
distinctNames names =
  case [name | name : _ : _ <- group (sort names)] of
    [] -> Right ()
    duplicates -> Left ("Functions with the same name: " ++ unwords duplicates)

-- | Splits the functions, which are given with the names of the types they
-- belong to, into the modules for each of 'letters'.
byLetter :: Api -> String -> String -> [(String, [Function])] -> [String]
byLetter api parent what grouped =
  [ renderModule
      api
      (parent ++ "." ++ [letter])
      ("Functions of the " ++ what ++ " whose names start with " ++ [letter] ++ ".")
      [f | (name, functions) <- grouped, startsWith letter name, f <- functions]
  | letter <- letters
  ]
  where
    startsWith letter = (== [letter]) . map toUpper . take 1

-- Godot.Enums -----------------------------------------------------------------

-- | The name of the type of an enumeration: @Node.InternalMode@ becomes
-- @NodeInternalMode@.
enumTypeName :: String -> String
enumTypeName name = case break (== '.') name of
  (part, []) -> capitalize part
  (part, _ : rest) -> capitalize part ++ enumTypeName rest

-- | The qualified name of the type of the enumeration with the name.
enumReference :: Api -> String -> Either String String
enumReference api name
  | any ((== name) . enumName) (apiEnums api) =
      let new = enumTypeName name
       in Right ("Godot.Enums." ++ map toUpper (take 1 new) ++ "." ++ new)
  | otherwise = Left ("Unknown enum " ++ name)

-- | The names of the values in Haskell, in their order: the name of the type,
-- followed by the name of the value without the words which every value of the
-- enumeration begins with. @FREEZE_MODE_KINEMATIC@ of @RigidBody3D.FreezeMode@
-- becomes @RigidBody3DFreezeModeKinematic@.
enumConstructors :: Enumeration -> [(String, Integer)]
enumConstructors e = [(prefix ++ concatMap word (drop shared parts), number) | (parts, number) <- split]
  where
    prefix = enumTypeName (enumName e)
    split = [(wordsOf name, number) | (name, number) <- enumValues e]
    -- Every value keeps at least its last word.
    shared = case map fst split of
      [] -> 0
      all'@(first : _) ->
        length (takeWhile common (zip [0 ..] (take (minimum (map length all') - 1) first)))
        where
          common (i, w) = all (\other -> other !! i == w) all'
    wordsOf name = case break (== '_') name of
      (part, []) -> [part]
      (part, _ : rest) -> part : wordsOf rest
    word = capitalize . map toLower

-- | The constructor for the values which are not in the table.
unrecognized :: Enumeration -> String
unrecognized e = enumTypeName (enumName e) ++ "Unrecognized"

-- | The type of an enumeration with its instance. Several names of one number
-- make one constructor and pattern synonyms.
renderEnum :: Api -> Enumeration -> [String]
renderEnum api e =
  [ "data " ++ name,
    "  = " ++ intercalate "\n  | " (map (constructorWith . fst) constructors ++ [unrecognized e ++ " !Int64"]),
    "  deriving (Eq, Show)",
    "",
    "-- | By number",
    "instance Ord " ++ name ++ " where",
    "  compare = comparing E.toRaw",
    "",
    "instance E.EngineEnum " ++ name ++ " where",
    "  toRaw value = case value of"
  ]
    ++ ["    " ++ constructor ++ " -> " ++ show number | (constructor, number) <- constructors]
    ++ [ "    " ++ unrecognized e ++ " number -> number",
         "  fromRaw number = case number of"
       ]
    ++ ["    " ++ show number ++ " -> " ++ constructor | (constructor, number) <- constructors]
    ++ [ "    _ -> " ++ unrecognized e ++ " number",
         ""
       ]
    ++ concat
      [ documentationOf alias ++ ["pattern " ++ alias ++ " :: " ++ name, "pattern " ++ alias ++ " = " ++ constructor, ""]
      | (alias, constructor) <- aliases
      ]
  where
    name = enumTypeName (enumName e)
    (constructors, aliases) = foldl place ([], []) (enumConstructors e)
    constructorWith constructor = intercalate "\n    " (documentationOf constructor ++ [constructor])
    -- The values keep their order, so their names in the engine can be paired.
    documentationOf constructor =
      case lookup constructor (zip (map fst (enumConstructors e)) (map fst (enumValues e))) of
        Just value -> commentFor api ["value", enumName e, value]
        Nothing -> []
    place (made, other) (constructor, number) =
      case [c | (c, n) <- made, n == number] of
        original : _ -> (made, other ++ [(constructor, original)])
        [] -> (made ++ [(constructor, number)], other)

-- | The export of a type with its constructors and pattern synonyms, without
-- the constructor of the values which are not in the table.
exportOf :: Enumeration -> String
exportOf e =
  enumTypeName (enumName e) ++ " (" ++ intercalate ", " (map fst (enumConstructors e)) ++ ")"

-- | Renders the modules of the enumerations, one for each of 'letters'.
renderEnums :: Api -> Either String [String]
renderEnums api = do
  unique "Enumerations with the same name" (map (enumTypeName . enumName) (apiEnums api))
  unique
    "Values of enumerations with the same name"
    (concat [unrecognized e : map fst (enumConstructors e) | e <- apiEnums api])
  pure (map enumModule letters)
  where
    unique what names = case [n | n : _ : _ <- group (sort names)] of
      [] -> Right ()
      duplicates -> Left (what ++ ": " ++ unwords duplicates)
    enumModule letter =
      let own = [e | e <- apiEnums api, take 1 (map toUpper (enumTypeName (enumName e))) == [letter]]
          name = "Godot.Enums." ++ [letter]
       in unlines $
            [ "{-# LANGUAGE PatternSynonyms #-}",
              "",
              "-- | Enumerations of the engine whose names start with " ++ [letter] ++ ".",
              "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
              "-- Do not edit."
            ]
              ++ if null own
                then ["module " ++ name ++ " () where"]
                else
                  [ "module " ++ name,
                    "  ( " ++ intercalate ",\n    " (map exportOf own),
                    "  )",
                    "where",
                    "",
                    "import Data.Int (Int64)",
                    "import Data.Ord (comparing)",
                    "import qualified Godot.Enumeration as E",
                    ""
                  ]
                    ++ concatMap (renderEnum api) own

-- Godot.Singletons ------------------------------------------------------------

-- | Renders the module with the names of the singletons, which their methods
-- accept in place of their objects, and the type classes which say so.
renderSingletons :: Api -> Either String String
renderSingletons api = do
  classes <- receiverClasses api
  singletons <- mapM declaration (apiSingletons api)
  let exports =
        [receiverClass cls ++ " (..)" | cls <- classes]
          ++ [standIn singleton ++ " (..)" | (singleton, _) <- apiSingletons api]
  instances <- mapM receiver classes
  pure . unlines $
    [ "{-# LANGUAGE FlexibleInstances #-}",
      "",
      "-- | The singletons of the engine, to call their methods on.",
      "--",
      "-- A method of the class of a singleton, or of an ancestor of that class,",
      "-- takes an object as usual, or the value named after the singleton, such as",
      "-- @InputSingleton@, which stands for its object.",
      "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
      "-- Do not edit."
    ]
      ++ if null exports
        then ["module Godot.Singletons () where"]
        else
          [ "module Godot.Singletons",
            "  ( " ++ intercalate ",\n    " exports,
            "  )",
            "where",
            "",
            "import qualified Godot.ClassTypes as O",
            "import qualified Godot.Core as C",
            ""
          ]
            ++ concat instances
            ++ concat singletons
  where
    standIn singleton = singleton ++ "Singleton"
    receiver cls = do
      chain <- ancestry api cls
      pure $
        [ "-- | What the methods of @" ++ cls ++ "@ can be called on.",
          "class " ++ receiverClass cls ++ " receiver where",
          "  " ++ receiverMethod cls ++ " :: receiver -> C.GodotM (C.Obj ())",
          "",
          "-- | The objects of the class and of those derived from it."
        ]
          ++ instanceOf cls ("(C.Obj " ++ classList "O." chain "sub" ++ ")") "pure . C.unsafeRetypeObject"
    instanceOf cls instanceType definition =
      [ "instance " ++ receiverClass cls ++ " " ++ instanceType ++ " where",
        "  " ++ receiverMethod cls ++ " = " ++ definition,
        "  {-# INLINE " ++ receiverMethod cls ++ " #-}",
        ""
      ]
    declaration (singleton, singletonClass) = do
      classes <- ancestry api singletonClass
      let object = "(\\_ -> C.unsafeRetypeObject <$> C.singletonObject " ++ show singleton ++ ")"
      pure $
        [ "-- | Stands for the object of the singleton @" ++ singleton ++ "@.",
          "data " ++ standIn singleton ++ " = " ++ standIn singleton,
          ""
        ]
          ++ concat [instanceOf cls (standIn singleton) object | cls <- classes]

-- | Renders every module of 'generatedModules', in their order.
renderBindings :: Api -> Either String [String]
renderBindings api = do
  types <- renderTypes api
  variant <- renderVariant api
  builtins <- renderBuiltins api
  classes <- renderClasses api
  utility <- renderUtility api
  enums <- renderEnums api
  tags <- renderClassTags api
  singletons <- renderSingletons api
  virtualModules <- renderVirtuals api
  classTypes <- renderClassTypes api
  engineClasses <- renderEngineClasses api
  kinds <- renderKinds api
  signalModules <- renderSignals api
  -- The names have to be distinct across the modules too, as users combine them.
  allFunctions <-
    concat
      <$> sequence
        [ concat <$> mapM (builtinFunctions api) (apiBuiltins api),
          concat <$> mapM (classFunctions api) (apiClasses api),
          utilityFunctions api
        ]
  described <- concat <$> mapM (virtualDescriptions api) (apiClasses api)
  receivers <- receiverClasses api
  distinctNames
    ( map functionName allFunctions
        ++ map receiverMethod receivers
        ++ map descriptionName described
        ++ map (classValue . className) (apiClasses api)
        ++ map (conversion . className) (apiClasses api)
        ++ concat [[kindFunction (className cls), kindTable (className cls)] | cls <- apiClasses api]
        ++ map signalValue (apiSignals api)
    )
  pure ([types, variant] ++ builtins ++ classes ++ [utility] ++ enums ++ [tags, singletons] ++ virtualModules ++ [classTypes, engineClasses] ++ kinds ++ signalModules ++ [renderApi api])

-- Godot.Signals ---------------------------------------------------------------

signalValue :: SignalSpec -> String
signalValue s = fieldPrefix (signalOwner s) ++ "Signal" ++ camelCase (signalOfEngine s)

-- | Renders the modules with the descriptions of the signals, one for each of
-- 'letters'. Those with pointers are left out.
renderSignals :: Api -> Either String [String]
renderSignals api = do
  rendered <- mapM describe (apiSignals api)
  pure
    [ signalModule letter [own | (owner, own) <- catMaybes rendered, map toUpper (take 1 owner) == [letter]]
    | letter <- letters
    ]
  where
    describe s = do
      kinds <- mapM (kindOf api) (signalArguments s)
      chain <- ancestry api (signalOwner s)
      if any isPointer kinds
        then pure Nothing
        else do
          let name = signalValue s
              numbers' = [0 .. length kinds - 1]
              values = ["v" ++ show i | i <- numbers']
              variables = ["a" ++ show i | i <- numbers']
              function = intercalate " -> " (map haskellType kinds ++ ["GodotM ()"])
          let passed = [sending kind variable | (kind, variable) <- zip kinds variables]
          readings <- mapM (\(i, kind) -> reading ("argument " ++ show i ++ " of " ++ name) kind ("v" ++ show i)) (zip numbers' kinds)
          pure $
            Just
              ( signalOwner s,
                ( name,
                  "S.ObjectSignal " ++ classList "T." chain "sub" ++ " (" ++ function ++ ")",
                  commentFor api ["signal", signalOwner s, signalOfEngine s]
                    ++ [ name ++ " :: S.ObjectSignal " ++ classList "T." chain "sub" ++ " (" ++ function ++ ")",
                         name ++ " =",
                         "  S.unsafeTypedSignal",
                         "    " ++ show (signalOfEngine s),
                         "    ( \\function arguments -> case arguments of",
                         "        " ++ list values ++ " -> do"
                       ]
                    ++ ["          " ++ variable ++ " <- " ++ read' | (variable, read') <- zip variables readings]
                    ++ [ "          " ++ unwords ("function" : variables),
                         "        _ -> S.wrongArguments " ++ show name ++ " arguments",
                         "    )",
                         "    (\\" ++ unwords ("send" : variables) ++ " -> send " ++ list passed ++ ")",
                         ""
                       ]
                )
              )

    isPointer RawPointer = True
    isPointer _ = False

    -- The Variant of the argument
    sending kind variable =
      case kind of
        Boolean -> "V.VariantBool " ++ variable
        ByValue "Int64" -> "V.VariantInt " ++ variable
        ByValue "Double" -> "V.VariantFloat " ++ variable
        ByValue name -> constructorOf name ++ " " ++ variable
        Owned name -> constructorOf name ++ " " ++ variable
        Text name -> "V.Variant" ++ name ++ " " ++ variable
        AnyValue -> variable
        Enumerated _ -> "V.VariantInt (E.toRaw " ++ variable ++ ")"
        Flagged _ -> "V.VariantInt (E.flagsToRaw " ++ variable ++ ")"
        EngineObject presence _ cls ->
          let upcast = if cls == "Object" then "" else "fmap O.asObject "
           in case presence of
                Nullable
                  | null upcast -> "V.VariantObject " ++ variable
                  | otherwise -> "V.VariantObject (" ++ upcast ++ variable ++ ")"
                Required
                  | null upcast -> "V.VariantObject (Just " ++ variable ++ ")"
                  | otherwise -> "V.VariantObject (Just (O.asObject " ++ variable ++ "))"
        RawPointer -> variable

    -- The action which reads the argument from its Variant
    reading what kind value =
      case kind of
        Boolean -> pure (matching ["V.VariantBool x -> Just x"])
        ByValue "Int64" -> pure (matching ["V.VariantInt x -> Just x"])
        ByValue "Double" -> pure (matching ["V.VariantFloat x -> Just x", "V.VariantInt x -> Just (fromIntegral x)"])
        ByValue name -> pure (matching [constructorOf name ++ " x -> Just x"])
        Owned name -> pure (matching [constructorOf name ++ " x -> Just x"])
        -- A script may emit any of the types of text.
        Text _ -> pure (matching ["V.Variant" ++ t ++ " x -> Just x" | t <- convertedTypes])
        AnyValue -> pure ("pure " ++ value)
        Enumerated _ -> pure (matching ["V.VariantInt x -> Just (E.fromRaw x)"])
        Flagged _ -> pure (matching ["V.VariantInt x -> Just (E.flagsFromRaw x)"])
        EngineObject presence _ cls ->
          let found
                | cls == "Object" = "S.anyObjectArgument " ++ show what ++ " " ++ value
                | otherwise = "S.objectArgument " ++ show what ++ " T." ++ classValue cls ++ " " ++ value
           in pure $ case presence of
                Nullable -> found
                Required -> found ++ " >>= S.requiredArgument " ++ show what
        RawPointer -> Left ("A pointer as an argument of a signal: " ++ what)
      where
        matching alternatives =
          "S.argument " ++ show what ++ " (\\given -> case given of { " ++ intercalate "; " (alternatives ++ ["_ -> Nothing"]) ++ " }) " ++ value

    constructorOf "GArray" = "V.VariantArray"
    constructorOf name = "V.Variant" ++ capitalize name

    signalModule letter own =
      let name = "Godot.Signals." ++ [letter]
          signatures = concat [signature | (_, signature, _) <- own]
          types =
            "Obj"
              : "Object"
              : [ typeName (builtinName b)
                | b <- apiBuiltins api,
                  builtinName b `notElem` primitiveTypes ++ convertedTypes
                ]
       in unlines $
            [ "{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-matches #-}",
              "",
              "-- | Signals of the classes whose names start with " ++ [letter] ++ ".",
              "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
              "-- Do not edit."
            ]
              ++ if null own
                then ["module " ++ name ++ " () where"]
                else
                  [ "module " ++ name,
                    "  ( " ++ intercalate ",\n    " [exported | (exported, _, _) <- own],
                    "  )",
                    "where",
                    "",
                    "import Data.Int (Int64)",
                    "import qualified Godot.ClassTags as T",
                    "import qualified Godot.ClassTypes as O",
                    "import Godot.Core (GodotM)",
                    "import qualified Godot.Enumeration as E",
                    "import qualified Godot.Signal as S",
                    "import Godot.Types (" ++ intercalate ", " types ++ ")",
                    "import Godot.Variant (Variant)",
                    "import qualified Godot.Variant as V"
                  ]
                    ++ [ "import qualified Godot.Enums." ++ [other]
                       | other <- letters,
                         ("Godot.Enums." ++ [other] ++ ".") `isInfixOf` signatures
                       ]
                    ++ [""]
                    ++ concat [rendered | (_, _, rendered) <- own]

-- Godot.Api -------------------------------------------------------------------

-- | Renders the module which re-exports every other generated module, so that
-- the bindings can be imported without knowing which of them has a name. The
-- names are distinct across the modules.
renderApi :: Api -> String
renderApi api =
  unlines $
    [ -- Some of the modules are empty.
      "{-# OPTIONS_GHC -Wno-unused-imports -Wno-dodgy-exports #-}",
      "",
      "-- | Every generated binding of the engine in one module.",
      "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
      "-- Do not edit.",
      "module Godot.Api",
      "  ( " ++ intercalate ",\n    " ["module " ++ name | name <- modules],
      "  )",
      "where",
      ""
    ]
      ++ ["import " ++ name | name <- modules]
  where
    modules =
      [ map dotted (take (length file - length (".hs" :: String)) file)
      | file <- toList generatedModules,
        file /= apiModule
      ]
    dotted c = if isPathSeparator c then '.' else c

-- Godot.ClassTags and Godot.Virtuals -------------------------------------------

-- | The type which stands for a class in the list of a class and its ancestors.
classTag :: String -> String
classTag name = name ++ "Tag"

-- | The name of the value for a class as a parent.
classValue :: String -> String
classValue name = fieldPrefix name ++ "Class"

-- | The class and those it is derived from, starting with the root.
ancestry :: Api -> String -> Either String [String]
ancestry api = go []
  where
    go seen name
      | name `elem` seen = Left ("A class is derived from itself: " ++ name)
      | otherwise = case [c | c <- apiClasses api, className c == name] of
          cls : _ -> maybe (Right (name : seen)) (go (name : seen)) (classInherits cls)
          [] -> Left ("Unknown class " ++ name)

-- | The type which lists the classes, with the given type for the classes
-- derived from the last one.
classList :: String -> [String] -> String -> String
classList qualifier names end =
  foldr (\name rest -> "(" ++ qualifier ++ classTag name ++ " " ++ rest ++ ")") end names

-- | The name of the function which takes an object to be of an ancestor class.
conversion :: String -> String
conversion name = "as" ++ name

-- | Renders the module with the types of the classes. It only depends on the
-- representation of objects, so every other module can import it.
renderClassTypes :: Api -> Either String String
renderClassTypes api = do
  declarations <- mapM declaration (apiClasses api)
  let exports =
        concat [[classTag (className c), className c, conversion (className c)] | c <- apiClasses api]
  pure . unlines $
    [ "-- | The types of the objects of the classes of the engine.",
      "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
      "-- Do not edit.",
      "module Godot.ClassTypes",
      "  ( " ++ intercalate ",\n    " exports,
      "  )",
      "where",
      "",
      "import Godot.Object.Internal (Obj, Object, ObjectTag, unsafeRetypeObject)",
      "import Godot.ObjectClass (ObjectClass (..), ownClass)",
      ""
    ]
      ++ concat declarations
  where
    declaration cls = do
      let name = className cls
      chain <- ancestry api name
      let function = conversion name
      -- The root is declared with the representation of objects.
      pure $
        if name == "Object"
          then
            [ "-- | Any object as one of which only that is known.",
              function ++ " :: Obj c -> Object",
              function ++ " = unsafeRetypeObject",
              ""
            ]
          else
            commentFor api ["class", name]
              ++ ["data " ++ classTag name ++ " sub", ""]
              ++ [ "instance (ObjectClass sub) => ObjectClass (" ++ classTag name ++ " sub) where",
                   "  classChain = ownClass " ++ show name,
                   ""
                 ]
              ++ commentFor api ["class", name]
              ++ [ "type " ++ name ++ " = Obj " ++ classList "" chain "()",
                   "",
                   "-- | An object of @" ++ name ++ "@ or of a class derived from it as a @" ++ name ++ "@, such as",
                   "-- for a list of objects of several classes.",
                   function ++ " :: Obj " ++ classList "" chain "sub" ++ " -> " ++ name,
                   function ++ " = unsafeRetypeObject",
                   ""
                 ]

-- | Renders the module with every class as a parent.
renderClassTags :: Api -> Either String String
renderClassTags api = do
  declarations <- mapM declaration (apiClasses api)
  let exports =
        concat [[classTag (className c), classValue (className c)] | c <- apiClasses api]
  pure . unlines $
    [ "-- | The classes of the engine as values, such as for the parent of a class of",
      "-- an extension or for 'Godot.Cast.castTo'.",
      "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
      "-- Do not edit.",
      "module Godot.ClassTags",
      "  ( " ++ intercalate ",\n    " exports,
      "  )",
      "where",
      "",
      "import Godot.ClassTypes",
      "import Godot.VirtualMethod (EngineClass, unsafeEngineClass)",
      ""
    ]
      ++ concat declarations
  where
    declaration cls = do
      let name = className cls
      names <- ancestry api name
      pure $
        commentFor api ["class", name]
          ++ [ classValue name ++ " :: EngineClass " ++ classList "" names "()",
               classValue name ++ " = unsafeEngineClass " ++ show name,
               ""
             ]

-- Godot.EngineClasses and Godot.Kinds -----------------------------------------

-- | Renders the module which tells the class of an object among those of the
-- dump.
renderEngineClasses :: Api -> Either String String
renderEngineClasses api = do
  depths <- mapM (\c -> (,) (className c) . length <$> ancestry api (className c)) (apiClasses api)
  let deepestFirst = map fst (sortOn (negate . snd) depths)
  pure . unlines $
    [ "-- | The class of an object among those of the engine.",
      "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
      "-- Do not edit.",
      "module Godot.EngineClasses (engineClassOf) where",
      "",
      "import qualified Data.Set as Set",
      "import Godot.Cast (resolveClass)",
      "import Godot.Classes.C (classDBGetParentClass)",
      "import Godot.Classes.O (objectGetClass, objectIsClass)",
      "import qualified Godot.ClassTypes as O",
      "import qualified Godot.Core as C",
      "import Godot.Singletons (ClassDBSingleton (..))",
      "",
      "-- | The name of the class of the object, if the engine has described it in the",
      "-- dump. Otherwise, as for a class of an extension, the name of its nearest",
      "-- ancestor which is described.",
      "engineClassOf :: C.Obj c -> C.GodotM String",
      "engineClassOf object = do",
      "  let any' = O.asObject object",
      "  name <- objectGetClass any'",
      "  C.cachedClassName name $",
      "    resolveClass (`Set.member` known) (classDBGetParentClass ClassDBSingleton) (objectIsClass any') deepestFirst name",
      "",
      "known :: Set.Set String",
      "known = Set.fromList deepestFirst",
      "",
      "-- | Every class, derived ones before their ancestors",
      "deepestFirst :: [String]",
      "deepestFirst =",
      "  [ " ++ intercalate ",\n    " (map show deepestFirst),
      "  ]"
    ]

kindType, kindFunction, kindTable :: String -> String
kindType name = name ++ "Kind"
kindFunction name = fieldPrefix name ++ "Kind"
kindTable name = fieldPrefix name ++ "Kinds"

-- | Renders the modules with the sum types of the classes which have derived
-- ones, one for each of 'letters'.
renderKinds :: Api -> Either String [String]
renderKinds api = do
  chains <- mapM (\c -> (,) (className c) <$> ancestry api (className c)) (apiClasses api)
  let below name = [derived | (derived, chain) <- chains, derived /= name, name `elem` chain]
  grouped <- mapM (\(name, chain) -> kind name chain (below name)) [c | c <- chains, not (null (below (fst c)))]
  pure [kindModule letter [own | (name, own) <- grouped, map toUpper (take 1 name) == [letter]] | letter <- letters]
  where
    kind name chain derived = do
      let sumType = kindType name
          itself = sumType ++ "Itself"
          constructor other = sumType ++ other
          alternatives =
            (itself ++ " !O." ++ name) : [constructor other ++ " !O." ++ other | other <- derived]
          entries =
            ["(" ++ show other ++ ", " ++ constructor other ++ " . C.unsafeRetypeObject)" | other <- derived]
      pure
        ( name,
          ( [sumType ++ " (..)", kindFunction name],
            [ "-- | What an object of @" ++ name ++ "@ is: of the class itself, or of one of those",
              "-- derived from it.",
              "data " ++ sumType,
              "  = " ++ intercalate "\n  | " alternatives,
              "",
              "-- | Tells which class the object is of. A class which the dump of the engine",
              "-- does not describe, such as one of an extension, counts as its nearest",
              "-- ancestor which is described.",
              kindFunction name ++ " :: C.Obj " ++ classList "O." chain "sub" ++ " -> C.GodotM " ++ sumType,
              kindFunction name ++ " object = do",
              "  name <- E.engineClassOf object",
              "  pure $ case Map.lookup name " ++ kindTable name ++ " of",
              "    Just make -> make (C.unsafeRetypeObject object)",
              "    Nothing -> " ++ itself ++ " (C.unsafeRetypeObject object)",
              "",
              kindTable name ++ " :: Map.Map String (C.Obj () -> " ++ sumType ++ ")",
              kindTable name ++ " =",
              "  Map.fromList",
              "    [ " ++ intercalate ",\n      " entries,
              "    ]",
              ""
            ]
          )
        )
    kindModule letter own =
      let name = "Godot.Kinds." ++ [letter]
       in unlines $
            [ "-- | Sum types of the classes whose names start with " ++ [letter] ++ ".",
              "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
              "-- Do not edit."
            ]
              ++ if null own
                then ["module " ++ name ++ " () where"]
                else
                  [ "module " ++ name,
                    "  ( " ++ intercalate ",\n    " (concatMap fst own),
                    "  )",
                    "where",
                    "",
                    "import qualified Data.Map.Strict as Map",
                    "import qualified Godot.ClassTypes as O",
                    "import qualified Godot.Core as C",
                    "import qualified Godot.EngineClasses as E",
                    ""
                  ]
                    ++ concatMap snd own

-- | The description of a virtual method.
data Description = Description
  { descriptionName :: String,
    descriptionSignature :: String,
    descriptionLines :: [String],
    -- | The key of the description in 'apiDocs'
    descriptionKey :: [String]
  }

-- | The descriptions of the virtual methods of a class. Those with pointers are
-- left out, as nothing could make sure of what the pointers refer to.
virtualDescriptions :: Api -> Class -> Either String [Description]
virtualDescriptions api cls = do
  chain <- ancestry api (className cls)
  described <- mapM (describe chain) (classVirtuals cls)
  pure (catMaybes described)
  where
    describe chain m = do
      kinds <- mapM (kindOf api) (methodArguments m)
      result <- mapM (kindOf api) (methodReturn m)
      if any isPointer (kinds ++ maybe [] pure result)
        then pure Nothing
        else Just <$> description chain m kinds result

    isPointer RawPointer = True
    isPointer _ = False

    description chain m kinds result = do
      writer <- maybe (Right "S.returnNothing result") (resultWriter (methodReturn m)) result
      let name = fieldPrefix (className cls) ++ "Virtual" ++ camelCase (methodName m)
          variables = ["a" ++ show i | i <- [0 .. length kinds - 1]]
          implementation = intercalate " -> " (map haskellType kinds ++ ["GodotM " ++ maybe "()" haskellType result])
          reads' =
            [ "    " ++ variable ++ " <- " ++ checked index kind ++ argumentReader kind ++ " arguments " ++ show index
            | (index, variable, kind) <- zip3 [0 :: Int ..] variables kinds
            ]
          checked index (EngineObject Required _ _) =
            "C.requireObject " ++ show ("argument " ++ show index ++ " of " ++ name) ++ " =<< "
          checked _ _ = ""
      pure
        ( Description
            name
            ( "V.VirtualMethod "
                ++ classList "T." chain "sub"
                ++ " ("
                ++ implementation
                ++ ")"
            )
            ( [ name ++ " =",
                "  V.unsafeVirtualMethod " ++ show (methodName m) ++ " " ++ defaultOf result ++ " $ \\implementation arguments result -> C.withContext $ \\ctx -> do"
              ]
                ++ reads'
                ++ [ "    value <- C.runGodot ctx (" ++ unwords ("implementation" : variables) ++ ")",
                     "    " ++ writer ++ " value"
                   ]
            )
            ["method", className cls, methodName m]
        )

    argumentReader kind = case kind of
      Boolean -> "S.argumentBool"
      ByValue _ -> "S.argumentStorable"
      Text name -> "S.argument" ++ name ++ " ctx"
      AnyValue -> "S.argumentVariant ctx"
      EngineObject _ Unknown _ -> "S.argumentObject ctx"
      EngineObject _ Counted _ -> "S.argumentReference ctx"
      EngineObject _ Uncounted _ -> "S.argumentBorrowed"
      RawPointer -> "S.argumentStorable"
      Enumerated _ -> "E.fromRaw <$> S.argumentStorable"
      Flagged _ -> "E.flagsFromRaw <$> S.argumentStorable"
      Owned _ -> "S.argumentOpaque ctx"

    resultWriter spelled kind = case kind of
      Boolean -> Right "S.returnBool result"
      ByValue _ -> Right "S.returnStorable result"
      Text name -> Right ("S.return" ++ name ++ " ctx result")
      AnyValue -> Right "S.returnVariant ctx result"
      EngineObject Nullable Counted _ -> Right "S.returnReference ctx result"
      EngineObject Nullable _ _ -> Right "S.returnObject result"
      EngineObject Required Counted _ -> Right "S.returnReference ctx result . Just $"
      EngineObject Required _ _ -> Right "S.returnObject result . Just $"
      RawPointer -> Left "A pointer as a result"
      Enumerated _ -> Right "S.returnStorable result . E.toRaw $"
      Flagged _ -> Right "S.returnStorable result . E.flagsToRaw $"
      Owned _
        | maybe False ("typedarray::" `isPrefixOf`) spelled -> do
            hash <- assignHash
            Right ("S.returnTypedArray ctx " ++ show hash ++ " result")
        | otherwise -> Right "S.returnOpaque ctx result"

    assignHash =
      case [methodHash m | b <- apiBuiltins api, builtinName b == "Array", m <- builtinMethods b, methodName m == "assign"] of
        hash : _ -> Right hash
        [] -> Left "No method Array.assign"

    -- Only results in plain memory may be left uninitialized by the engine.
    defaultOf result = case result of
      Just Boolean -> stored "Word8"
      Just (ByValue name) -> stored name
      Just (Enumerated _) -> stored "Int64"
      Just (Flagged _) -> stored "Int64"
      Just (EngineObject _ Unknown _) -> stored "(Ptr ())"
      Just (EngineObject _ Uncounted _) -> stored "(Ptr ())"
      _ -> "S.noDefault"
    stored name = "(S.defaultStorable (Proxy :: Proxy " ++ name ++ "))"

-- | Renders the modules with the descriptions of the virtual methods, one for
-- each of 'letters'.
renderVirtuals :: Api -> Either String [String]
renderVirtuals api = do
  grouped <- mapM (\c -> (,) (className c) <$> virtualDescriptions api c) (apiClasses api)
  pure
    [ virtualModule letter [d | (name, own) <- grouped, map toUpper (take 1 name) == [letter], d <- own]
    | letter <- letters
    ]
  where
    virtualModule letter own =
      let name = "Godot.Virtuals." ++ [letter]
          signatures = concatMap descriptionSignature own
          types =
            "Obj"
              : "Object"
              : [ typeName (builtinName b)
                | b <- apiBuiltins api,
                  builtinName b `notElem` primitiveTypes ++ convertedTypes
                ]
       in unlines $
            [ "{-# LANGUAGE ScopedTypeVariables #-}",
              "{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-matches #-}",
              "",
              "-- | Virtual methods of the classes whose names start with " ++ [letter] ++ ".",
              "-- Generated from @extension_api.json@ of " ++ apiVersion api ++ ".",
              "-- Do not edit."
            ]
              ++ if null own
                then ["module " ++ name ++ " () where"]
                else
                  [ "module " ++ name,
                    "  ( " ++ intercalate ",\n    " (map descriptionName own),
                    "  )",
                    "where",
                    "",
                    "import Data.Int (Int64)",
                    "import Data.Proxy (Proxy (..))",
                    "import Data.Word (Word8)",
                    "import Foreign.Ptr (Ptr)",
                    "import qualified Godot.ClassTags as T",
                    "import Godot.Core (GodotM)",
                    "import qualified Godot.Core as C",
                    "import qualified Godot.Enumeration as E",
                    "import qualified Godot.Support as S",
                    "import Godot.Types (" ++ intercalate ", " types ++ ")",
                    "import qualified Godot.ClassTypes as O",
                    "import Godot.Variant (Variant)",
                    "import qualified Godot.VirtualMethod as V"
                  ]
                    ++ [ "import qualified Godot.Enums." ++ [other]
                       | other <- letters,
                         ("Godot.Enums." ++ [other] ++ ".") `isInfixOf` signatures
                       ]
                    ++ [""]
                    ++ concat
                      [ commentFor api (descriptionKey d)
                          ++ (descriptionName d ++ " :: " ++ descriptionSignature d)
                          : descriptionLines d
                          ++ [""]
                      | d <- own
                      ]

renderModule :: Api -> String -> String -> [Function] -> String
renderModule api name description functions =
  unlines $
    [ "{-# OPTIONS_GHC -Wno-unused-imports #-}",
      "",
      "-- | " ++ description,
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
            "import Foreign.Ptr (Ptr)",
            "import Godot.Core (GodotM)",
            "import qualified Godot.Core as C",
            "import qualified Godot.Support as S",
            -- Only the types: their fields could clash with the functions.
            "import Godot.Types (" ++ intercalate ", " types ++ ")",
            "import qualified Godot.ClassTypes as O",
            "import Godot.Variant (Variant)",
            "import qualified Godot.Variant as V",
            "import qualified Godot.Enumeration as E"
          ]
            ++ ["import qualified Godot.Singletons as R" | received]
            ++ [ "import qualified Godot.Enums." ++ [letter]
               | letter <- letters,
                 any (isInfixOf ("Godot.Enums." ++ [letter] ++ ".")) signatureTypes
               ]
            ++ [""]
            ++ concatMap (renderFunction api) functions
  where
    received = not (null [() | Function {functionBody = OnReceiver _ _} <- functions])
    signatureTypes = concat [functionResult f : map snd (functionParameters f) | f <- functions]
    types =
      "Obj"
        : "Object"
        : [ typeName (builtinName b)
          | b <- apiBuiltins api,
            builtinName b `notElem` primitiveTypes ++ convertedTypes
          ]
