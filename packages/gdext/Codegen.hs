{-# LANGUAGE OverloadedStrings #-}

-- | Generator of the bindings, driven by @extension_api.json@. It runs as a
-- build hook of @gdext@ (see @SetupHooks.hs@).
--
-- The memory layouts are those of the @float_64@ build configuration.
module Codegen
  ( Api (..),
    Builtin (..),
    Member (..),
    generate,
    generatedModules,
    renderTypes,
    fieldPrefix,
  )
where

import Data.Aeson
  ( FromJSON (..),
    Key,
    Object,
    eitherDecodeFileStrict',
    withObject,
    (.:),
  )
import Data.Aeson.Types (Parser)
import Data.Char (isUpper, toLower, toUpper)
import Data.List (intercalate, sortOn)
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
    apiVariantTypes :: [(String, Int)]
  }

data Member = Member
  { memberName :: String,
    memberOffset :: Int,
    -- | @float@, @int32@ or the name of another type with a fixed layout
    memberMeta :: String
  }

data Builtin = Builtin
  { builtinName :: String,
    builtinHasDestructor :: Bool
  }

buildConfiguration :: String
buildConfiguration = "float_64"

instance FromJSON Member where
  parseJSON = withObject "member" $ \o ->
    Member <$> o .: "member" <*> o .: "offset" <*> o .: "meta"

instance FromJSON Builtin where
  parseJSON = withObject "builtin class" $ \o ->
    Builtin <$> o .: "name" <*> o .: "has_destructor"

instance FromJSON Api where
  parseJSON = withObject "extension API" $ \o -> do
    header <- o .: "header"
    sizes <- o .: "builtin_class_sizes" >>= select "sizes"
    layouts <- o .: "builtin_class_member_offsets" >>= select "classes"
    enums <- o .: "global_enums"
    variantTypes <- namedEntry "Variant.Type" enums >>= (.: "values")
    Api
      <$> header .: "version_full_name"
      <*> header .: "precision"
      <*> mapM (pair "size") sizes
      <*> mapM (pair "members") layouts
      <*> o .: "builtin_classes"
      <*> mapM (pair "value") variantTypes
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
generatedModules = ("Godot" </> "Types.hs") :| []

-- | Reads the API dump and writes 'generatedModules' to the directory.
generate :: FilePath -> FilePath -> IO ()
generate apiFile outDir = do
  -- Remove old outputs so that a failed run cannot leave stale files behind.
  mapM_ (removePathForcibly . (outDir </>)) generatedModules
  api <- either fail pure =<< eitherDecodeFileStrict' apiFile
  types <- either fail pure (renderTypes api)
  mapM_ (uncurry write) (zip (toList generatedModules) [types])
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
      fieldType <- memberType (memberMeta member)
      Right (fieldPrefix name ++ capitalize (memberName member) ++ " :: !" ++ fieldType)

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
