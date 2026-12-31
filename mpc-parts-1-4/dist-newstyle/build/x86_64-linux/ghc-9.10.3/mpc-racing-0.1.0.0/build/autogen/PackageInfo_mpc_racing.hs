{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_mpc_racing (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "mpc_racing"
version :: Version
version = Version [0,1,0,0] []

synopsis :: String
synopsis = "Functional MPC for autonomous racing, Parts I to IV"
copyright :: String
copyright = ""
homepage :: String
homepage = ""
