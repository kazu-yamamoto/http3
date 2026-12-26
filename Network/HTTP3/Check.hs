{-# LANGUAGE OverloadedStrings #-}

-- | Finding malformed messages (RFC 9114, section 4.1.2).
--
-- What the decoder refuses by itself is not looked for here: pseudo-header
-- fields that are unknown, repeated or after a regular one, and upper-case
-- letters in names.
module Network.HTTP3.Check (
    malformedRequest,
    malformedResponse,
    malformedTrailers,
    contentLength,
) where

import Control.Exception qualified as E
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C8

import Imports
import Network.HTTP3.Error

-- | Whether a request is malformed (RFC 9114, sections 4.3.1 and 4.4).
malformedRequest :: TokenHeaderTable -> Bool
malformedRequest tbl@(ths, vt) =
    isJust (get tokenStatus)
        || isNothing mMethod
        || not (all visible $ catMaybes [mMethod, mScheme, mAuthority, mPath])
        || isJust (malformedHeader tbl)
        || not target
  where
    get t = getFieldValue t vt
    mMethod = get tokenMethod
    mScheme = get tokenScheme
    mAuthority = get tokenAuthority
    mPath = get tokenPath
    target
        | mMethod == Just "CONNECT" =
            isNothing mScheme && isNothing mPath && isJust mAuthority && sameHost
        | otherwise = isJust mScheme && isJust mPath && sameHost
    -- :authority or Host, neither empty, and the same if both are there.
    sameHost = case maybeToList mAuthority ++ [v | (t, v) <- ths, t == tokenHost] of
        [] -> False
        h : hs -> h /= "" && all (== h) hs
    -- Not empty, and no space or control, which would break up the request
    -- line of HTTP/1.1.
    visible v = v /= "" && BS.all (\w -> w > 0x20 && w /= 0x7f) v

-- | Why a response is malformed, if it is: :status is the only pseudo-header
--   field of one, and a must (RFC 9114, section 4.3.2).
malformedResponse :: TokenHeaderTable -> Maybe E.SomeException
malformedResponse tbl@(_, vt)
    | maybe True (not . isStatus) (getFieldValue tokenStatus vt) = Just malformed
    | hasAny vt requestPseudos = Just malformed
    | otherwise = malformedHeader tbl
  where
    isStatus v = BS.length v == 3 && BS.all isDigit8 v

-- | Why trailers are malformed, if they are: they have no pseudo-header
--   fields (RFC 9114, section 4.3).
malformedTrailers :: TokenHeaderTable -> Maybe E.SomeException
malformedTrailers (ths, vt)
    | hasAny vt $ tokenStatus : requestPseudos = Just malformed
    | otherwise = malformedFields ths

-- | The regular fields of a header section.  Every content-length is to be
--   a number, and the same one (RFC 9110, section 8.6).
malformedHeader :: TokenHeaderTable -> Maybe E.SomeException
malformedHeader (ths, _) = malformedFields ths <|> badLength
  where
    lengths = [v | (t, v) <- ths, t == tokenContentLength]
    badLength = case lengths of
        [] -> Nothing
        l : ls -> case find (isNothing . parseLength) lengths <|> find (/= l) ls of
            Nothing -> Nothing
            Just v -> Just $ E.toException $ InvalidContentLength v

malformedFields :: TokenHeaderList -> Maybe E.SomeException
malformedFields = asum . map check
  where
    -- RFC 9114, section 4.2: "any message containing connection-specific
    -- fields MUST be treated as malformed", TE with "trailers" excepted.
    check (t, v)
        | name `elem` connectionSpecific || (t == tokenTE && v /= "trailers") =
            Just $ E.toException $ ConnectionSpecificField name
        | BS.any (`elem` [0x00, 0x0a, 0x0d]) v || not (BS.all isNameOctet name) =
            Just malformed
        | otherwise = Nothing
      where
        name = foldedCase $ tokenKey t
    connectionSpecific =
        ["connection", "keep-alive", "proxy-connection", "transfer-encoding", "upgrade"]
    -- RFC 9114, section 10.3: a name HTTP/1.1 could not carry.
    isNameOctet w = w > 0x20 && w < 0x7f && w /= 0x3a

requestPseudos :: [Token]
requestPseudos = [tokenMethod, tokenScheme, tokenAuthority, tokenPath]

hasAny :: ValueTable -> [Token] -> Bool
hasAny vt = any $ \t -> isJust $ getFieldValue t vt

malformed :: E.SomeException
malformed = E.toException $ StreamResetIsSent H3MessageError

-- | The content-length of a message, if it has one.
contentLength :: ValueTable -> Maybe Int
contentLength vt = getFieldValue tokenContentLength vt >>= parseLength

-- | Digits alone (RFC 9110, section 8.6), few enough not to overflow.
parseLength :: ByteString -> Maybe Int
parseLength v
    | v /= "" && BS.length v <= 18 && BS.all isDigit8 v = fst <$> C8.readInt v
    | otherwise = Nothing

isDigit8 :: Word8 -> Bool
isDigit8 w = w >= 0x30 && w <= 0x39
