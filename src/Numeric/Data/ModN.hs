{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- | Provides the 'ModN' type for modular arithmetic.
--
-- @since 0.1
module Numeric.Data.ModN
  ( -- * Type
    ModN (MkModN),

    -- * Creation
    Internal.mkModN,
    mkModNTH,
    Internal.unsafeModN,
    Internal.reallyUnsafeModN,

    -- * Elimination
    unModN,

    -- * Functions
    unsafeLiftModN,
    unsafeLiftModN2,
    unsafeLiftModN3,

    -- * Optics
    -- $optics
    _MkModN,
    rmatching,
  )
where

import Data.Bounds (MaybeUpperBounded)
import Data.Typeable (Typeable)
import GHC.TypeNats (KnownNat)
import Language.Haskell.TH.Syntax (Code, Lift, Q)
import Numeric.Algebra (MEuclidean)
import Numeric.Convert.Integer (FromInteger, ToInteger)
import Numeric.Data.Internal.Utils (rmatching)
import Numeric.Data.Internal.Utils qualified as Utils
import Numeric.Data.ModN.Internal (ModN (MkModN, UnsafeModN))
import Numeric.Data.ModN.Internal qualified as Internal
import Optics.Core (ReversedPrism', prism, re)

-- $setup
-- >>> :set -XDataKinds
-- >>> :set -XTemplateHaskell
-- >>> import Data.Int (Int8)
-- >>> import Numeric.Data.ModN.Internal (mkModN)

-- | @since 0.1
unModN :: ModN n a -> a
unModN (UnsafeModN x) = x
{-# INLINE unModN #-}

-- | Template haskell for creating a 'ModN' at compile-time.
--
-- ==== __Examples__
-- >>> $$(mkModNTH @11 7)
-- MkModN 7 (mod 11)
--
-- @since 0.1
mkModNTH ::
  forall n a.
  ( FromInteger a,
    Lift a,
    ToInteger a,
    KnownNat n,
    MaybeUpperBounded a,
    MEuclidean a,
    Typeable a
  ) =>
  a ->
  Code Q (ModN n a)
mkModNTH = Utils.liftErrorTH . Internal.mkModN
{-# INLINEABLE mkModNTH #-}

-- $optics
-- We provide a 'ReversedPrism'' '_MkModN' that allows for total
-- elimination and partial construction, along with a 'Optics.Core.LabelOptic' 'Optics.Core.Getter'
-- for @#unModN@.
--
-- ==== __Examples__
--
-- >>> :set -XOverloadedLabels
-- >>> import Optics.Core (view)
-- >>> let n = $$(mkModNTH @7 9)
-- >>> view #unModN n
-- 2

-- | 'ReversedPrism'' that enables total elimination and partial construction.
--
-- ==== __Examples__
-- >>> import Optics.Core (view)
-- >>> n = $$(mkModNTH @7 9)
-- >>> view _MkModN n
-- 2
--
-- >>> rmatching (_MkModN @7) 9
-- Right (MkModN 2 (mod 7))
--
-- >>> rmatching (_MkModN @128) (9 :: Int8)
-- Left 9
--
-- @since 0.1
_MkModN ::
  forall n a.
  ( FromInteger a,
    ToInteger a,
    KnownNat n,
    MaybeUpperBounded a,
    MEuclidean a,
    Typeable a
  ) =>
  ReversedPrism' (ModN n a) a
_MkModN = re (prism unModN g)
  where
    g x = case Internal.mkModN x of
      Left _ -> Left x
      Right x' -> Right x'
{-# INLINEABLE _MkModN #-}

-- | Lifts an unsafe unary function onto a 'ModN'.
--
-- @since 0.1
unsafeLiftModN ::
  ( FromInteger b,
    KnownNat p,
    MaybeUpperBounded b,
    MEuclidean b,
    ToInteger b,
    Typeable b
  ) =>
  (a -> b) ->
  ModN p a ->
  ModN p b
unsafeLiftModN f (UnsafeModN x) = Internal.unsafeModN (f x)
{-# INLINEABLE unsafeLiftModN #-}

-- | Lifts an unsafe binary function onto a 'ModN'.
--
-- @since 0.1
unsafeLiftModN2 ::
  ( FromInteger c,
    KnownNat p,
    MaybeUpperBounded c,
    MEuclidean c,
    ToInteger c,
    Typeable c
  ) =>
  (a -> b -> c) ->
  ModN p a ->
  ModN p b ->
  ModN p c
unsafeLiftModN2 f (UnsafeModN x1) (UnsafeModN x2) =
  Internal.unsafeModN (f x1 x2)
{-# INLINEABLE unsafeLiftModN2 #-}

-- | Lifts an unsafe 3-ary function onto a 'ModN'.
--
-- @since 0.1
unsafeLiftModN3 ::
  ( FromInteger d,
    KnownNat p,
    MaybeUpperBounded d,
    MEuclidean d,
    ToInteger d,
    Typeable d
  ) =>
  (a -> b -> c -> d) ->
  ModN p a ->
  ModN p b ->
  ModN p c ->
  ModN p d
unsafeLiftModN3 f (UnsafeModN x1) (UnsafeModN x2) (UnsafeModN x3) =
  Internal.unsafeModN (f x1 x2 x3)
{-# INLINEABLE unsafeLiftModN3 #-}
