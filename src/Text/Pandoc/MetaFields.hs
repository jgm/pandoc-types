{-# LANGUAGE DeriveDataTypeable, DeriveGeneric, DeriveTraversable,
    DerivingStrategies, GeneralizedNewtypeDeriving #-}

{-
Copyright (c) 2026, John MacFarlane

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
   Module      : Text.Pandoc.MetaFields
   Copyright   : Copyright (C) 2026 John MacFarlane
   License     : BSD3

   Maintainer  : John MacFarlane <jgm@berkeley.edu>
   Stability   : alpha
   Portability : portable

A map from 'Text' keys to values that keeps its fields in the order
in which they were added.  This is used for the fields of 'Meta' and
'MetaMap'.  The representation is abstract, so that it can be changed
without breaking code that uses this module.

This module is intended to be imported qualified:

> import qualified Text.Pandoc.MetaFields as MF
-}
module Text.Pandoc.MetaFields
  ( MetaFields
    -- * Construction
  , empty
  , singleton
  , fromList
    -- * Query
  , null
  , size
  , member
  , lookup
  , findWithDefault
    -- * Modification
  , insert
  , insertWith
  , delete
  , adjust
  , alter
    -- * Combination
  , union
  , unionWith
    -- * Traversal
  , mapWithKey
  , traverseWithKey
  , foldrWithKey
  , filter
  , filterWithKey
    -- * Conversion
  , toList
  , keys
  , elems
  ) where

import Prelude hiding (lookup, null, filter)
import Data.Data (Data)
import GHC.Generics (Generic)
import Control.DeepSeq (NFData)
import Data.Text (Text)
import qualified Data.HashMap.Strict.InsOrd as OM
import qualified Data.Map as M
import Data.Aeson (ToJSON(..), FromJSON(..), Value(..), object, pairs, (.=))
import qualified Data.Aeson.Key as K

-- | A map from 'Text' keys to values, which keeps its fields in the
-- order in which they were added.
newtype MetaFields a = MetaFields (OM.InsOrdHashMap Text a)
  deriving stock (Data, Generic, Functor, Foldable, Traversable)
  deriving newtype (Eq, Ord, Show, Read, NFData)

-- The fields are encoded in order, as a JSON object.  (The aeson
-- instances for 'InsOrdHashMap' would encode a map as an array of
-- key/value pairs.)  Decoding with 'parseJSON' cannot preserve the
-- order of fields given as an object, because aeson's 'Object' does
-- not record the order of its keys; so an array of key/value pairs is
-- also accepted.  This is what 'Text.Pandoc.Definition.decodePandoc'
-- uses to preserve the order of metadata fields.

instance ToJSON a => ToJSON (MetaFields a) where
  toJSON m = object [K.fromText k .= v | (k, v) <- toList m]
  toEncoding m = pairs $ mconcat [K.fromText k .= v | (k, v) <- toList m]

instance FromJSON a => FromJSON (MetaFields a) where
  parseJSON v@(Array _) = fromList <$> parseJSON v
  parseJSON v = fromList . M.toList <$> parseJSON v

-- | The empty map.
empty :: MetaFields a
empty = MetaFields OM.empty

-- | A map with a single field.
singleton :: Text -> a -> MetaFields a
singleton k v = MetaFields (OM.singleton k v)

-- | Build a map from a list of key/value pairs, in order.  If a key
-- occurs more than once, the last value wins, but the field keeps the
-- position of its first occurrence.
fromList :: [(Text, a)] -> MetaFields a
fromList = MetaFields . OM.fromList

-- | Is the map empty?
null :: MetaFields a -> Bool
null (MetaFields m) = OM.null m

-- | The number of fields in the map.
size :: MetaFields a -> Int
size (MetaFields m) = OM.size m

-- | Is the key a field of the map?
member :: Text -> MetaFields a -> Bool
member k (MetaFields m) = OM.member k m

-- | Look up the value of a field.
lookup :: Text -> MetaFields a -> Maybe a
lookup k (MetaFields m) = OM.lookup k m

-- | Look up the value of a field, returning a default if it is absent.
findWithDefault :: a -> Text -> MetaFields a -> a
findWithDefault d k (MetaFields m) = OM.lookupDefault d k m

-- | Insert a field.  An existing field keeps its position; a new field
-- is added at the end.
insert :: Text -> a -> MetaFields a -> MetaFields a
insert k v (MetaFields m) = MetaFields (OM.insert k v m)

-- | Insert a field, combining with an existing value using the
-- function (applied to the new value and the old value).
insertWith :: (a -> a -> a) -> Text -> a -> MetaFields a -> MetaFields a
insertWith f k v (MetaFields m) = MetaFields (OM.insertWith f k v m)

-- | Remove a field.
delete :: Text -> MetaFields a -> MetaFields a
delete k (MetaFields m) = MetaFields (OM.delete k m)

-- | Apply a function to the value of a field, if it is present.
adjust :: (a -> a) -> Text -> MetaFields a -> MetaFields a
adjust f k (MetaFields m) = MetaFields (OM.adjust f k m)

-- | Insert, update, or delete a field.  An existing field keeps its
-- position; a new field is added at the end.
alter :: (Maybe a -> Maybe a) -> Text -> MetaFields a -> MetaFields a
alter f k (MetaFields m) = MetaFields (OM.alter f k m)

-- | Left-biased union: fields in both maps take their value and
-- position from the first map.  Fields only in the second map are
-- added at the end.
union :: MetaFields a -> MetaFields a -> MetaFields a
union (MetaFields m1) (MetaFields m2) = MetaFields (OM.union m1 m2)

-- | Union with a combining function (applied to the value from the
-- first map and the value from the second).  Fields keep their
-- position from the first map.
unionWith :: (a -> a -> a) -> MetaFields a -> MetaFields a -> MetaFields a
unionWith f (MetaFields m1) (MetaFields m2) = MetaFields (OM.unionWith f m1 m2)

-- | Map a function over the values, with access to the keys.
mapWithKey :: (Text -> a -> b) -> MetaFields a -> MetaFields b
mapWithKey f (MetaFields m) = MetaFields (OM.mapWithKey f m)

-- | Traverse the fields in order, with access to the keys.
traverseWithKey :: Applicative f
                => (Text -> a -> f b) -> MetaFields a -> f (MetaFields b)
traverseWithKey f (MetaFields m) = MetaFields <$> OM.traverseWithKey f m

-- | Right fold over the fields in order, with access to the keys.
foldrWithKey :: (Text -> a -> b -> b) -> b -> MetaFields a -> b
foldrWithKey f z (MetaFields m) = OM.foldrWithKey f z m

-- | Keep only the fields whose values satisfy the predicate.
filter :: (a -> Bool) -> MetaFields a -> MetaFields a
filter p (MetaFields m) = MetaFields (OM.filter p m)

-- | Keep only the fields that satisfy the predicate.
filterWithKey :: (Text -> a -> Bool) -> MetaFields a -> MetaFields a
filterWithKey p (MetaFields m) = MetaFields (OM.filterWithKey p m)

-- | The fields as a list of key/value pairs, in order.
toList :: MetaFields a -> [(Text, a)]
toList (MetaFields m) = OM.toList m

-- | The keys, in order.
keys :: MetaFields a -> [Text]
keys (MetaFields m) = OM.keys m

-- | The values, in order.
elems :: MetaFields a -> [a]
elems (MetaFields m) = OM.elems m
