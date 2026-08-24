-----------------------------------------------------------------------------
-- |
-- Module      :  Data.BEncode
-- Copyright   :  (c) 2005 Jesper Louis Andersen <jlouis@mongers.org>
--                    2006 Lemmih <lemmih@gmail.com>
-- License     :  BSD3
-- Maintainer  :  lemmih@gmail.com
-- Stability   :  believed to be stable
-- Portability :  portable
--
-- Provides a BEncode data type is well as functions for converting this
-- data type to and from a String.
--
-- Also supplies a number of properties which the module must satisfy.
-----------------------------------------------------------------------------
module Data.BEncode
  (
   -- * Data types
   BEncode(..),
   -- * Functions
   bRead,
   bShow,
   bPack
  )
where

import qualified Data.Map as Map
import Data.Map (Map)
import Data.List (sort)
import Text.ParserCombinators.Parsec
import qualified Data.ByteString.Lazy.Char8 as L
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Binary
import Control.Arrow ((>>>))

import Data.BEncode.Lexer ( Token (..), lexer )


type BParser a = GenParser Token () a

{- | The B-coding defines an abstract syntax tree given as a simple
     data type here
-}
data BEncode = BInt Integer
             | BString L.ByteString
             | BList [BEncode]
             | BDict (Map String BEncode)
               deriving (Eq, Ord, Show)

instance Binary BEncode where
    put e = put (BS.concat $ L.toChunks $ bPack e)
    get = do s <- get
             case bRead (L.fromChunks [s]) of
               Just e  -> return e
               Nothing -> fail "Failed to parse BEncoded data"

-- Source position is pretty useless in BEncoded data. FIXME
updatePos :: (SourcePos -> Token -> [Token] -> SourcePos)
updatePos pos _ _ = pos

bToken :: Token -> BParser ()
bToken t = tokenPrim show updatePos fn
    where fn t' | t' == t = Just ()
          fn _ = Nothing

token' :: (Token -> Maybe a) -> BParser a
token' = tokenPrim show updatePos

tnumber :: BParser Integer
tnumber = token' fn
    where fn (TNumber i) = Just i
          fn _ = Nothing

tstring :: BParser L.ByteString
tstring = token' fn
    where fn (TString str) = Just str
          fn _ = Nothing

withToken :: Token -> BParser a -> BParser a
withToken tok
    = between (bToken tok) (bToken TEnd)

--------------------------------------------------------------
--------------------------------------------------------------

bInt :: BParser BEncode
bInt = withToken TInt $ fmap BInt tnumber

bString :: BParser BEncode
bString = fmap BString tstring

bList :: BParser BEncode
bList = withToken TList $ fmap BList (many bParse)

guardMsg :: MonadFail m => Bool -> String -> m ()
guardMsg b s = if not b then fail s else pure ()

-- | Dictionary keys are stored as 'String', but on the wire they are raw
--   byte strings. We encode\/decode them as UTF-8 so that the mapping
--   between the two is lossless (unlike truncating each 'Char' to a byte).
encodeKey :: String -> L.ByteString
encodeKey = LBS.fromStrict . TE.encodeUtf8 . T.pack

decodeKey :: L.ByteString -> BParser String
decodeKey bs = case TE.decodeUtf8' (LBS.toStrict bs) of
    Left _  -> fail "dictionary key is not valid UTF-8"
    Right t -> pure (T.unpack t)

bDict :: BParser BEncode
bDict = withToken TDict $ fmap (BDict . Map.fromAscList) (checkList =<< many bAssocList)
  where
    checkList lst = do
        guardMsg (lst == sort lst) "dictionary not sorted"
        pure lst
    bAssocList = (,) <$> (tstring >>= decodeKey) <*> bParse

bParse :: BParser BEncode
bParse = bDict <|> bList <|> bString <|> bInt

eitherToMaybe :: Either e a -> Maybe a
eitherToMaybe (Left _)  = Nothing
eitherToMaybe (Right x) = Just x

{- | bRead is a conversion routine. It assumes a B-coded string as input
     and attempts a parse of it into a BEncode data type
-}
bRead :: L.ByteString -> Maybe BEncode
bRead =  eitherToMaybe . parse bParse "" . lexer

-- | Render a BEncode structure to a B-coded string
bShow :: BEncode -> ShowS
bShow = bShow'
  where
    sc = showChar
    ss = showString
    sKV (k,v) = sString k (length k) . bShow' v
    sDict dict = foldr ((.) . sKV) id (Map.toAscList dict)
    sList = foldr ((.) . bShow') id
    sString str len = shows len . sc ':' . ss str
    bShow' b =
      case b of
        BInt i    -> sc 'i' . shows i . sc 'e'
        BString s -> sString (L.unpack s) (L.length s)
        BList bl  -> sc 'l' . sList bl . sc 'e'
        BDict bd  -> sc 'd' . sDict bd . sc 'e'

startTag :: BEncode -> BS.ByteString
startTag v = BS.pack $ case v of
    BInt _ -> "i"
    BList _ -> "l"
    BDict _ -> "d"
    _ -> error "No start tag specified for " ++ show v

endTag :: BS.ByteString
endTag = BS.pack "e"

bPack :: BEncode -> L.ByteString
bPack be = L.fromChunks (bPack' be [])
  where 
    intTag = BS.pack "i"
    colonTag = BS.pack ":"
    listTag = BS.pack "l"
    dictTag = BS.pack "d"

    sString s r =
        BS.pack (show (length (LBS.unpack s)))
          : colonTag
          : L.toChunks s
            ++ r
    
    bPack' (BString s) r = sString s r 
    bPack' (BInt i)    r = intTag : BS.pack (show i) : endTag : r
    bPack' (BList bl)  r = listTag : foldr bPack' (endTag : r) bl
    bPack' (BDict bd)  r =
        dictTag
          : foldr
              (\(k, v) -> sString (encodeKey k) . bPack' v)
              (endTag : r)
              (Map.toAscList bd)

--check be = bShow be "" == L.unpack (bPack be)
