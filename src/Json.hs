-- | A minimal JSON writer, enough to export data for the viewer.
module Json
  ( JSON (..)
  , encodeJSON
  ) where

import Data.List (intercalate)

data JSON
  = JNum Double
  | JInt Int
  | JStr String
  | JBool Bool
  | JArr [JSON]
  | JObj [(String, JSON)]

encodeJSON :: JSON -> String
encodeJSON (JNum x)  = show x
encodeJSON (JInt n)  = show n
encodeJSON (JStr s)  = quote s
encodeJSON (JBool b) = if b then "true" else "false"
encodeJSON (JArr xs) = "[" ++ intercalate "," (map encodeJSON xs) ++ "]"
encodeJSON (JObj kv) = "{" ++ intercalate "," [quote k ++ ":" ++ encodeJSON v | (k, v) <- kv] ++ "}"

-- | A JSON string literal.  Escapes quotes, backslashes and control characters.
quote :: String -> String
quote s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc c | c < ' '   = "\\u" ++ pad (hex (fromEnum c))
          | otherwise = [c]
    hex n = let (q, r) = n `divMod` 16
                d = "0123456789abcdef" !! r
            in if q == 0 then [d] else hex q ++ [d]
    pad h = replicate (4 - length h) '0' ++ h
