{-# LANGUAGE OverloadedStrings #-}
module CafWrapperCSE (P(..), names, disp) where

-- See Note [CSE for wrapper calls in CAFs] in GHC.Core.Opt.CSE.
-- The Text literals in `names` become CAFs  lvl = unpackCStringAscii# lit
-- (the wrapper is not inlined into a CAF).  In `disp`, the same Text values
-- appear inside the lambda (from a RULE on T.pack . show that fires after
-- float-out) with the wrapper inlined.  CSE must still replace them by the
-- CAFs, so that `disp` does not rebuild the Text on every call.

import qualified Data.Text as T

data P = Google | Wise deriving Show

names :: [T.Text]
names = ["Google", "Wise"]

disp :: P -> T.Text
disp = T.pack . show
