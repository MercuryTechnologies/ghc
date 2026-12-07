module CafWrapper (T(..), caf, pap) where

-- See Note [Do not inline wrappers into CAFs] in GHC.Core.Opt.Simplify.Inline

data T = MkT Int Int

-- NOINLINE: f and g get a worker/wrapper split with a CPR'd result,
-- so their wrappers re-box:  f x = case $wf x of (# a, b #) -> MkT a b
f :: Int -> T
f x = MkT (x + 1) (x * 2)
{-# NOINLINE f #-}

g :: Int -> Int -> T
g x y = MkT (x + y) (x - y)
{-# NOINLINE g #-}

-- A CAF: a saturated wrapper call.  The wrapper should NOT be inlined;
-- we expect  caf = f lvl  (a tail call), not  case $wf .. of .. -> MkT ..
caf :: T
caf = f 3

-- A partial application: a function, not a CAF.  The wrapper SHOULD still
-- be inlined, so pap is eta-expanded and calls the worker $wg directly.
pap :: Int -> T
pap = g 1
