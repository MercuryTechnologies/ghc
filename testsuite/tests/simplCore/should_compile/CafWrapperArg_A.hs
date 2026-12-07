module CafWrapperArg_A (span2) where

-- span2 gets a CPR worker/wrapper split, and its worker scrutinises the
-- components of its argument.
span2 :: (Int, Int) -> Int
span2 (l, u) | u < l        = 0
             | u - l > 1000 = error ("span2: too big " ++ show (l, u))
             | otherwise    = u - l + 1
