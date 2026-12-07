module CafWrapperValue_A (KeyFun(..), mkKey) where

data KeyFun a = KeyText (a -> String) (a -> Int) | KeyValue (a -> Bool)

render :: String -> String -> String
render s t = reverse s ++ "suffix" ++ t
{-# NOINLINE render #-}

measure :: String -> String -> Int
measure s t = length s * 3 + sum (map fromEnum t)
{-# NOINLINE measure #-}

-- mkKey gets a CPR worker/wrapper split whose worker is already a value:
--   $wmkKey = \f -> (# \x -> render (f x) (f x), \x -> measure (f x) (f x) #)
-- (like aeson's toJSONKeyText).
mkKey :: (a -> String) -> KeyFun a
mkKey f = KeyText (\x -> render (f x) (f x)) (\x -> measure (f x) (f x))
