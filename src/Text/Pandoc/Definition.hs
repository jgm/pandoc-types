{-# LANGUAGE OverloadedStrings, DeriveDataTypeable, DeriveGeneric,
    FlexibleContexts, GeneralizedNewtypeDeriving, PatternGuards, CPP,
    TemplateHaskell , PatternSynonyms, ViewPatterns, StrictData #-}

{-
Copyright (c) 2006-2023, John MacFarlane

All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

    * Redistributions of source code must retain the above copyright
      notice, this list of conditions and the following disclaimer.

    * Redistributions in binary form must reproduce the above
      copyright notice, this list of conditions and the following
      disclaimer in the documentation and/or other materials provided
      with the distribution.

    * Neither the name of John MacFarlane nor the names of other
      contributors may be used to endorse or promote products derived
      from this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
-}

{- |
   Module      : Text.Pandoc.Definition
   Copyright   : Copyright (C) 2006-2023 John MacFarlane
   License     : BSD3

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

Definition of 'Pandoc' data structure for format-neutral representation
of documents.
-}
module Text.Pandoc.Definition ( Pandoc(..)
                              , Meta(..)
                              , MetaValue(..)
                              , MetaFields
                              , nullMeta
                              , isNullMeta
                              , lookupMeta
                              , docTitle
                              , docAuthors
                              , docDate
                              , Block(..)
                              , pattern SimpleFigure
                              , Inline(..)
                              , ListAttributes
                              , ListNumberStyle(..)
                              , ListNumberDelim(..)
                              , Format(..)
                              , Attr
                              , nullAttr
                              , Caption(..)
                              , ShortCaption
                              , RowHeadColumns(..)
                              , Alignment(..)
                              , ColWidth(..)
                              , ColSpec
                              , Row(..)
                              , TableHead(..)
                              , TableBody(..)
                              , TableFoot(..)
                              , Cell(..)
                              , RowSpan(..)
                              , ColSpan(..)
                              , QuoteType(..)
                              , Target
                              , MathType(..)
                              , Citation(..)
                              , CitationMode(..)
                              , Reference(..)
                              , ReferenceMode(..)
                              , RefType(..)
                              , pandocTypesVersion
                              , decodePandoc
                              ) where

import Data.Generics (Data)
import Data.Ord (comparing)
import Data.Aeson
import Data.Aeson.TH (deriveJSON)
import qualified Data.Aeson.Types as Aeson
import qualified Data.Aeson.Key as K
import Data.Aeson.Encoding (pair)
import Data.Aeson.Decoding (toEitherValue)
import Data.Aeson.Decoding.ByteString.Lazy (lbsToTokens)
import Data.Aeson.Decoding.Tokens (Tokens(..), TkArray(..), TkRecord(..),
                                   Lit(..), Number(..))
import qualified Data.ByteString.Lazy as BL
import Control.Monad (unless)
import Text.Pandoc.MetaFields (MetaFields)
import qualified Text.Pandoc.MetaFields as MF
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Data.String
import Control.DeepSeq
import Paths_pandoc_types (version)
import Data.Version (Version, versionBranch)
import Control.Arrow (second)

data Pandoc = Pandoc Meta [Block]
              deriving (Eq, Ord, Read, Show, Data, Generic)

instance Semigroup Pandoc where
  (Pandoc m1 bs1) <> (Pandoc m2 bs2) =
    Pandoc (m1 <> m2) (bs1 <> bs2)
instance Monoid Pandoc where
  mempty = Pandoc mempty mempty
  mappend = (<>)

-- | Metadata for the document:  title, authors, date.
-- Fields are kept in the order in which they were added.
newtype Meta = Meta { unMeta :: MetaFields MetaValue }
               deriving (Eq, Ord, Show, Read, Data, Generic)

instance Semigroup Meta where
  (Meta m1) <> (Meta m2) = Meta (MF.unionWith (\_ v2 -> v2) m1 m2)
  -- note: if there are fields in both m1 and m2, m2's value wins,
  -- but the field keeps its position in m1.
instance Monoid Meta where
  mempty = Meta MF.empty
  mappend = (<>)

data MetaValue = MetaMap (MetaFields MetaValue)
               | MetaList [MetaValue]
               | MetaBool Bool
               | MetaString Text
               | MetaInlines [Inline]
               | MetaBlocks [Block]
               deriving (Eq, Ord, Show, Read, Data, Generic)

nullMeta :: Meta
nullMeta = Meta MF.empty

isNullMeta :: Meta -> Bool
isNullMeta (Meta m) = MF.null m

-- Helper functions to extract metadata

-- | Retrieve the metadata value for a given @key@.
lookupMeta :: Text -> Meta -> Maybe MetaValue
lookupMeta key (Meta m) = MF.lookup key m

-- | Extract document title from metadata; works just like the old @docTitle@.
docTitle :: Meta -> [Inline]
docTitle meta =
  case lookupMeta "title" meta of
         Just (MetaString s)           -> [Str s]
         Just (MetaInlines ils)        -> ils
         Just (MetaBlocks [Plain ils]) -> ils
         Just (MetaBlocks [Para ils])  -> ils
         _                             -> []

-- | Extract document authors from metadata; works just like the old
-- @docAuthors@.
docAuthors :: Meta -> [[Inline]]
docAuthors meta =
  case lookupMeta "author" meta of
        Just (MetaString s)    -> [[Str s]]
        Just (MetaInlines ils) -> [ils]
        Just (MetaList   ms)   -> [ils | MetaInlines ils <- ms] ++
                                  [ils | MetaBlocks [Plain ils] <- ms] ++
                                  [ils | MetaBlocks [Para ils]  <- ms] ++
                                  [[Str x] | MetaString x <- ms]
        _                      -> []

-- | Extract date from metadata; works just like the old @docDate@.
docDate :: Meta -> [Inline]
docDate meta =
  case lookupMeta "date" meta of
         Just (MetaString s)           -> [Str s]
         Just (MetaInlines ils)        -> ils
         Just (MetaBlocks [Plain ils]) -> ils
         Just (MetaBlocks [Para ils])  -> ils
         _                             -> []

-- | List attributes.  The first element of the triple is the
-- start number of the list.
type ListAttributes = (Int, ListNumberStyle, ListNumberDelim)

-- | Style of list numbers.
data ListNumberStyle = DefaultStyle
                     | Example
                     | Decimal
                     | LowerRoman
                     | UpperRoman
                     | LowerAlpha
                     | UpperAlpha deriving (Eq, Ord, Show, Read, Data, Generic)

-- | Delimiter of list numbers.
data ListNumberDelim = DefaultDelim
                     | Period
                     | OneParen
                     | TwoParens deriving (Eq, Ord, Show, Read, Data, Generic)

-- | Attributes: identifier, classes, key-value pairs
type Attr = (Text, [Text], [(Text, Text)])

nullAttr :: Attr
nullAttr = ("",[],[])

-- | Formats for raw blocks
newtype Format = Format Text
               deriving (Read, Show, Data, Generic, ToJSON, FromJSON)

instance IsString Format where
  fromString f = Format $ T.toCaseFold $ T.pack f

instance Eq Format where
  Format x == Format y = T.toCaseFold x == T.toCaseFold y

instance Ord Format where
  compare (Format x) (Format y) = compare (T.toCaseFold x) (T.toCaseFold y)

-- | The number of columns taken up by the row head of each row of a
-- 'TableBody'. The row body takes up the remaining columns.
newtype RowHeadColumns = RowHeadColumns Int
  deriving (Eq, Ord, Show, Read, Data, Generic, Num, Enum, ToJSON, FromJSON)

-- | Alignment of a table column.
data Alignment = AlignLeft
               | AlignRight
               | AlignCenter
               | AlignDefault deriving (Eq, Ord, Show, Read, Data, Generic)

-- | The width of a table column, as a percentage of the text width.
data ColWidth = ColWidth Double
              | ColWidthDefault deriving (Eq, Ord, Show, Read, Data, Generic)

-- | The specification for a single table column.
type ColSpec = (Alignment, ColWidth)

-- | A table row.
data Row = Row Attr [Cell]
  deriving (Eq, Ord, Show, Read, Data, Generic)

-- | The head of a table.
data TableHead = TableHead Attr [Row]
  deriving (Eq, Ord, Show, Read, Data, Generic)

-- | A body of a table, with an intermediate head, intermediate body,
-- and the specified number of row header columns in the intermediate
-- body.
data TableBody = TableBody Attr RowHeadColumns [Row] [Row]
  deriving (Eq, Ord, Show, Read, Data, Generic)

-- | The foot of a table.
data TableFoot = TableFoot Attr [Row]
  deriving (Eq, Ord, Show, Read, Data, Generic)

-- | A short caption, for use in, for instance, lists of figures.
type ShortCaption = [Inline]

-- | The caption of a table or figure, with optional short caption.
data Caption = Caption (Maybe ShortCaption) [Block]
  deriving (Eq, Ord, Show, Read, Data, Generic)

-- | A table cell.
data Cell = Cell Attr Alignment RowSpan ColSpan [Block]
  deriving (Eq, Ord, Show, Read, Data, Generic)

-- | The number of rows occupied by a cell; the height of a cell.
newtype RowSpan = RowSpan Int
  deriving (Eq, Ord, Show, Read, Data, Generic, Num, Enum, ToJSON, FromJSON)

-- | The number of columns occupied by a cell; the width of a cell.
newtype ColSpan = ColSpan Int
  deriving (Eq, Ord, Show, Read, Data, Generic, Num, Enum, ToJSON, FromJSON)

-- | Block element.
data Block
    -- | Plain text, not a paragraph
    = Plain [Inline]
    -- | Paragraph
    | Para [Inline]
    -- | Multiple non-breaking lines
    | LineBlock [[Inline]]
    -- | Code block (literal) with attributes
    | CodeBlock Attr Text
    -- | Raw block
    | RawBlock Format Text
    -- | Block quote (list of blocks)
    | BlockQuote [Block]
    -- | Ordered list (attributes and a list of items, each a list of
    -- blocks)
    | OrderedList ListAttributes [[Block]]
    -- | Bullet list (list of items, each a list of blocks)
    | BulletList [[Block]]
    -- | Definition list. Each list item is a pair consisting of a
    -- term (a list of inlines) and one or more definitions (each a
    -- list of blocks)
    | DefinitionList [([Inline],[[Block]])]
    -- | Header - level (integer) and text (inlines)
    | Header Int Attr [Inline]
    -- | Horizontal rule
    | HorizontalRule
    -- | Table, with attributes, caption, optional short caption,
    -- column alignments and widths (required), table head, table
    -- bodies, and table foot
    | Table Attr Caption [ColSpec] TableHead [TableBody] TableFoot
    -- | Figure, with attributes, caption, and content (list of blocks)
    | Figure Attr Caption [Block]
    -- | Generic block container with attributes
    | Div Attr [Block]
    deriving (Eq, Ord, Read, Show, Data, Generic)

-- | Type of quotation marks to use in Quoted inline.
data QuoteType = SingleQuote | DoubleQuote deriving (Show, Eq, Ord, Read, Data, Generic)

-- | Link target (URL, title).
type Target = (Text, Text)

isFigureTarget :: Target -> Maybe Target
isFigureTarget tgt
  | (src, Just tit) <- second (T.stripPrefix "fig:") tgt = Just (src, tit)
  | otherwise = Nothing

-- | Bidirectional pattern synonym
--
-- It can pass as a Block constructor
--
-- >>> SimpleFigure nullAttr [] (T.pack "", T.pack "title")
-- Para [Image ("",[],[]) [] ("","fig:title")]
--
--
-- It can be used to pattern match
-- >>> let img = Para [Image undefined undefined (undefined, T.pack "title")]
-- >>> case img of { SimpleFigure _ _ _ -> True; _ -> False }
-- False
-- >>> let fig = Para [Image undefined undefined (undefined, T.pack "fig:title")]
-- >>> case fig of { SimpleFigure _ _ tit -> snd tit; _ -> T.pack "" }
-- "title"
pattern SimpleFigure :: Attr -> [Inline] -> Target -> Block
pattern SimpleFigure attr figureCaption tgt <-
    Para [Image attr figureCaption
        (isFigureTarget -> Just tgt)]  where
  SimpleFigure attr figureCaption tgt =
    Para [Image attr figureCaption (second ("fig:" <>) tgt)]


-- | Type of math element (display or inline).
data MathType = DisplayMath | InlineMath deriving (Show, Eq, Ord, Read, Data, Generic)

-- | Inline elements.
data Inline
    = Str Text            -- ^ Text (string)
    | Emph [Inline]         -- ^ Emphasized text (list of inlines)
    | Underline [Inline]    -- ^  Underlined text (list of inlines)
    | Strong [Inline]       -- ^ Strongly emphasized text (list of inlines)
    | Strikeout [Inline]    -- ^ Strikeout text (list of inlines)
    | Superscript [Inline]  -- ^ Superscripted text (list of inlines)
    | Subscript [Inline]    -- ^ Subscripted text (list of inlines)
    | SmallCaps [Inline]    -- ^ Small caps text (list of inlines)
    | Quoted QuoteType [Inline] -- ^ Quoted text (list of inlines)
    | Cite [Citation]  [Inline] -- ^ Citation (list of inlines)
    | Ref Attr RefType [Reference] [Inline] -- ^ Reference (list of inlines)
    | Code Attr Text      -- ^ Inline code (literal)
    | Space                 -- ^ Inter-word space
    | SoftBreak             -- ^ Soft line break
    | LineBreak             -- ^ Hard line break
    | Math MathType Text  -- ^ TeX math (literal)
    | RawInline Format Text -- ^ Raw inline
    | Link Attr [Inline] Target  -- ^ Hyperlink: alt text (list of inlines), target
    | Image Attr [Inline] Target -- ^ Image:  alt text (list of inlines), target
    | Note [Block]          -- ^ Footnote or endnote
    | Span Attr [Inline]    -- ^ Generic inline container with attributes
    deriving (Show, Eq, Ord, Read, Data, Generic)

data Citation = Citation { citationId      :: Text
                         , citationPrefix  :: [Inline]
                         , citationSuffix  :: [Inline]
                         , citationMode    :: CitationMode
                         , citationNoteNum :: Int
                         , citationHash    :: Int
                         }
                deriving (Show, Eq, Read, Data, Generic)

instance Ord Citation where
    compare = comparing citationHash

data CitationMode = AuthorInText | SuppressAuthor | NormalCitation
                    deriving (Show, Eq, Ord, Read, Data, Generic)

data Reference = Reference
  { referenceId     :: Text
  , referencePrefix :: [Inline]
  , referenceSuffix :: [Inline]
  , referenceMode   :: ReferenceMode
  , referenceHash   :: Int
  } deriving (Show, Eq, Read, Typeable, Data, Generic)

instance Ord Reference where
  compare = comparing referenceHash

data ReferenceMode
  = UpperCasePrefix
  | LowerCasePrefix
  | SuppressPrefix
  | NormalReference
  deriving (Show, Eq, Read, Enum, Bounded, Typeable, Data, Generic)

data RefType
  = NumberRef
  | PageRef
  | RefTypeDefault
  deriving (Show, Eq, Ord, Read, Enum, Bounded, Typeable, Data, Generic)

-- ToJSON/FromJSON instances. Some are defined by hand so that we have
-- more control over the format.

$(let jsonOpts = defaultOptions
        { allNullaryToStringTag = False
        , sumEncoding = TaggedObject { tagFieldName = "t", contentsFieldName = "c" }
        }
  in concat <$> traverse (deriveJSON jsonOpts)
     [ ''CitationMode
     , ''Citation
     , ''ReferenceMode
     , ''RefType
     , ''Reference
     , ''QuoteType
     , ''MathType
     , ''ListNumberStyle
     , ''ListNumberDelim
     , ''Alignment
     , ''ColWidth
     , ''Row
     , ''Caption
     , ''TableHead
     , ''TableBody
     , ''TableFoot
     , ''Cell
     , ''Inline
     , ''Block
     ])

-- 'Meta' and 'MetaMap' are encoded using the instances for
-- 'MetaFields', which encode the fields in order, as a JSON object.

instance FromJSON Meta where
  parseJSON = fmap Meta . parseJSON
instance ToJSON Meta where
  toJSON (Meta m) = toJSON m
  toEncoding (Meta m) = toEncoding m

instance FromJSON MetaValue where
  parseJSON = withObject "MetaValue" $ \o -> do
    t <- o .: "t"
    case t :: Text of
      "MetaMap"     -> MetaMap <$> o .: "c"
      "MetaList"    -> MetaList <$> o .: "c"
      "MetaBool"    -> MetaBool <$> o .: "c"
      "MetaString"  -> MetaString <$> o .: "c"
      "MetaInlines" -> MetaInlines <$> o .: "c"
      "MetaBlocks"  -> MetaBlocks <$> o .: "c"
      _ -> fail $ "Unknown MetaValue constructor " ++ T.unpack t
instance ToJSON MetaValue where
  toJSON mv = object ["t" .= t, "c" .= c]
    where
      (t, c) = case mv of
        MetaMap m      -> ("MetaMap" :: Text, toJSON m)
        MetaList xs    -> ("MetaList", toJSON xs)
        MetaBool b     -> ("MetaBool", toJSON b)
        MetaString s   -> ("MetaString", toJSON s)
        MetaInlines xs -> ("MetaInlines", toJSON xs)
        MetaBlocks xs  -> ("MetaBlocks", toJSON xs)
  toEncoding mv = pairs $ ("t" .= t) <> pair "c" c
    where
      (t, c) = case mv of
        MetaMap m      -> ("MetaMap" :: Text, toEncoding m)
        MetaList xs    -> ("MetaList", toEncoding xs)
        MetaBool b     -> ("MetaBool", toEncoding b)
        MetaString s   -> ("MetaString", toEncoding s)
        MetaInlines xs -> ("MetaInlines", toEncoding xs)
        MetaBlocks xs  -> ("MetaBlocks", toEncoding xs)

-- | Note that decoding a 'Pandoc' with aeson's 'decode' or 'eitherDecode'
-- will not preserve the order of metadata fields, because aeson's 'Object'
-- does not record the order of its keys.  Use 'decodePandoc' instead
-- if the order matters.
instance FromJSON Pandoc where
  parseJSON (Object v) = do
    mbJVersion <- v .:? "pandoc-api-version"
    mapM_ fail (versionError mbJVersion)
    Pandoc <$> v .: "meta" <*> v .: "blocks"
  parseJSON _ = mempty

-- | The error for a missing or incompatible @pandoc-api-version@, if any.
versionError :: Maybe [Int] -> Maybe String
versionError (Just jVersion)
  | 1 : 23 : _ <- jVersion
  , 1 : 24 : _ <- versionBranch pandocTypesVersion
    = Nothing  -- 1.24's JSON format is compatible with 1.23's;
               -- the only difference is that maps are read as ordered maps.
  | x : y : _ <- jVersion
  , x' : y' : _ <- versionBranch pandocTypesVersion
  , x == x'
  , y == y' = Nothing
  | otherwise = Just $ mconcat [ "Incompatible API versions: "
                               , "encoded with "
                               , show jVersion
                               , " but attempted to decode with "
                               , show $ versionBranch pandocTypesVersion
                               , "."
                               ]
versionError Nothing = Just "JSON missing pandoc-api-version."

instance ToJSON Pandoc where
  toJSON (Pandoc meta blks) =
    object [ "pandoc-api-version" .= versionBranch pandocTypesVersion
           , "meta"               .= meta
           , "blocks"             .= blks
           ]
  toEncoding (Pandoc meta blks) =
    pairs $ mconcat [ "pandoc-api-version" .= versionBranch pandocTypesVersion
                    , "meta"               .= meta
                    , "blocks"             .= blks
                    ]

-- Instances for deepseq
instance NFData MetaValue
instance NFData Meta
instance NFData Citation
instance NFData Reference
instance NFData Alignment
instance NFData RowSpan
instance NFData ColSpan
instance NFData Cell
instance NFData Row
instance NFData TableHead
instance NFData TableBody
instance NFData TableFoot
instance NFData Caption
instance NFData Inline
instance NFData MathType
instance NFData Format
instance NFData CitationMode
instance NFData ReferenceMode
instance NFData RefType
instance NFData QuoteType
instance NFData ListNumberDelim
instance NFData ListNumberStyle
instance NFData ColWidth
instance NFData RowHeadColumns
instance NFData Block
instance NFData Pandoc

pandocTypesVersion :: Version
pandocTypesVersion = version

-- | Decode a 'Pandoc' document from JSON, preserving the order of
-- metadata fields.  (Decoding with aeson's 'decode' cannot preserve
-- this order, because aeson's 'Object' does not record the order of
-- its keys.)  The document is decoded one block at a time, so only
-- the current block's JSON is held in memory.  Metadata is parsed into
-- a tree that keeps keys in order, and its maps are converted to arrays
-- of key/value pairs before the usual 'FromJSON' instances are applied.
decodePandoc :: BL.ByteString -> Either String Pandoc
decodePandoc bs = do
  (result, rest) <- decodeTopLevel (lbsToTokens bs)
  unless (BL.all isJSONSpace rest) $
    Left "Unexpected data after the JSON document"
  either (\(path, msg) -> Left (Aeson.formatError path msg)) Right result
 where
  isJSONSpace w = w == 32 || w == 10 || w == 13 || w == 9

-- | The top-level fields of a serialized 'Pandoc', each already parsed.
data TopLevel = TopLevel
  { tlVersion :: Maybe (Either (Aeson.JSONPath, String) (Maybe [Int]))
  , tlMeta    :: Maybe (Either (Aeson.JSONPath, String) Meta)
  , tlBlocks  :: Maybe (Either (Aeson.JSONPath, String) [Block])
  }

-- | Decode a serialized 'Pandoc'.  Syntax errors are returned at once;
-- other errors are reported as the 'FromJSON' instance would report
-- them, after the whole document has been read.
decodeTopLevel :: Tokens k String
               -> Either String (Either (Aeson.JSONPath, String) Pandoc, k)
decodeTopLevel (TkRecordOpen record) = fields (TopLevel Nothing Nothing Nothing) record
 where
  fields tl rec =
    case rec of
      TkPair "pandoc-api-version" toks -> do
        (v, rest) <- toEitherValue toks
        fields tl{ tlVersion = Just (parseAt [Aeson.Key "pandoc-api-version"] v) } rest
      TkPair "meta" toks -> do
        (ov, rest) <- tokensToOValue toks
        fields tl{ tlMeta = Just (parseAt [Aeson.Key "meta"] (metaMapToValue ov)) } rest
      TkPair "blocks" (TkArrayOpen arr) -> do
        (bs, rest) <- blockArray 0 [] arr
        fields tl{ tlBlocks = Just bs } rest
      TkPair "blocks" toks -> do
        (v, rest) <- toEitherValue toks
        fields tl{ tlBlocks = Just (parseAt [Aeson.Key "blocks"] v) } rest
      TkPair _ toks -> do
        (_, rest) <- toEitherValue toks
        fields tl rest
      TkRecordEnd k -> Right (assemble tl, k)
      TkRecordErr e -> Left e
  blockArray :: Int -> [Block] -> TkArray k' String
             -> Either String (Either (Aeson.JSONPath, String) [Block], k')
  blockArray i acc arr =
    case arr of
      TkItem toks -> do
        (v, rest) <- toEitherValue toks
        case parseAt [Aeson.Key "blocks", Aeson.Index i] v of
          Left err -> do
            k <- skipItems rest
            Right (Left err, k)
          Right b -> blockArray (i + 1) (b : acc) rest
      TkArrayEnd k -> Right (Right (reverse acc), k)
      TkArrayErr e -> Left e
  skipItems arr =
    case arr of
      TkItem toks -> toEitherValue toks >>= skipItems . snd
      TkArrayEnd k -> Right k
      TkArrayErr e -> Left e
  assemble tl = do
    mbVersion <- maybe (Right Nothing) id (tlVersion tl)
    mapM_ (\msg -> Left ([], msg)) (versionError mbVersion)
    meta <- maybe (Left ([], "key \"meta\" not found")) id (tlMeta tl)
    blocks <- maybe (Left ([], "key \"blocks\" not found")) id (tlBlocks tl)
    Right (Pandoc meta blocks)
decodeTopLevel toks = do
  (v, k) <- toEitherValue toks
  Right (Aeson.iparseEither parseJSON v, k)

-- | Parse a value found at the given path.
parseAt :: FromJSON a => Aeson.JSONPath -> Value
        -> Either (Aeson.JSONPath, String) a
parseAt path v =
  either (\(p, msg) -> Left (path ++ p, msg)) Right (Aeson.iparseEither parseJSON v)

-- | A JSON value whose objects keep their keys in order.
data OValue = OObject [(Key, OValue)]
            | OArray [OValue]
            | OLeaf Value

tokensToOValue :: Tokens k String -> Either String (OValue, k)
tokensToOValue toks =
  case toks of
    TkLit LitNull k  -> Right (OLeaf Null, k)
    TkLit LitTrue k  -> Right (OLeaf (Bool True), k)
    TkLit LitFalse k -> Right (OLeaf (Bool False), k)
    TkText t k       -> Right (OLeaf (String t), k)
    TkNumber n k     -> Right (OLeaf (Number (toScientific n)), k)
    TkArrayOpen arr  -> arrayToOValue [] arr
    TkRecordOpen rec -> recordToOValue [] rec
    TkErr e          -> Left e
 where
  toScientific (NumInteger i)    = fromInteger i
  toScientific (NumDecimal x)    = x
  toScientific (NumScientific x) = x

arrayToOValue :: [OValue] -> TkArray k String -> Either String (OValue, k)
arrayToOValue acc arr =
  case arr of
    TkItem toks -> do
      (v, rest) <- tokensToOValue toks
      arrayToOValue (v : acc) rest
    TkArrayEnd k -> Right (OArray (reverse acc), k)
    TkArrayErr e -> Left e

recordToOValue :: [(Key, OValue)] -> TkRecord k String -> Either String (OValue, k)
recordToOValue acc rec =
  case rec of
    TkPair key toks -> do
      (v, rest) <- tokensToOValue toks
      recordToOValue ((key, v) : acc) rest
    TkRecordEnd k -> Right (OObject (reverse acc), k)
    TkRecordErr e -> Left e

-- | Convert to an ordinary 'Value', unchanged.
oValueToValue :: OValue -> Value
oValueToValue (OObject kvs) = object [(k, oValueToValue v) | (k, v) <- kvs]
oValueToValue (OArray vs)   = toJSON (map oValueToValue vs)
oValueToValue (OLeaf v)     = v

metaMapToValue :: OValue -> Value
metaMapToValue (OObject kvs) =
  toJSON [toJSON [String (K.toText k), metaValueToValue v] | (k, v) <- kvs]
metaMapToValue v = oValueToValue v

-- | Convert a serialized 'MetaValue', handling metadata maps nested in
-- @MetaMap@ and @MetaList@ values.
metaValueToValue :: OValue -> Value
metaValueToValue (OObject kvs) =
  case lookup "t" kvs of
    Just (OLeaf (String "MetaMap"))  -> withContents metaMapToValue
    Just (OLeaf (String "MetaList")) -> withContents metaListToValue
    _ -> oValueToValue (OObject kvs)
 where
  withContents f =
    object [ (k, if k == "c" then f v else oValueToValue v) | (k, v) <- kvs ]
  metaListToValue (OArray vs) = toJSON (map metaValueToValue vs)
  metaListToValue v = oValueToValue v
metaValueToValue v = oValueToValue v
