module CafWrapperValue (key) where

import CafWrapperValue_A

-- Inlining mkKey's wrapper and then its worker makes `key` a static KeyText
-- whose functions are specialised to `show`.  It must not stay a CAF that
-- calls mkKey.  See Note [Do not inline wrappers into CAFs].
key :: KeyFun Int
key = mkKey show
