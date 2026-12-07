module CafWrapperArg (n) where

import CafWrapperArg_A

-- The argument is a known value, so inlining span2's wrapper and then its
-- worker constant-folds `n` to a static I# 16#.  It must not stay a CAF that
-- calls span2.  See Note [Do not inline wrappers into CAFs].
n :: Int
n = span2 (3, 18)
