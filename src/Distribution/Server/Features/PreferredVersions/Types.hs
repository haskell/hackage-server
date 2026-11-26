module Distribution.Server.Features.PreferredVersions.Types where

import Distribution.Server.Framework.MemSize

import Distribution.Version

data VersionStatus = NormalVersion | DeprecatedVersion deriving (Show, Eq, Ord, Enum)

-- | A package's preferred version ranges and deprecated versions.
data PreferredInfo = PreferredInfo {
    preferredRanges :: [VersionRange],
    deprecatedVersions :: [Version]
} deriving (Show, Eq)

emptyPreferredInfo :: PreferredInfo
emptyPreferredInfo = PreferredInfo [] []


sumRange :: PreferredInfo -> Maybe VersionRange
sumRange (PreferredInfo ranges depr) =
    let range = simplifyVersionRange $ foldr intersectVersionRanges anyVersion (map notThisVersion depr ++ ranges)
    in if isAnyVersion range || isNoVersion range
        then Nothing
        else Just range

instance MemSize PreferredInfo where
    memSize (PreferredInfo a b) = memSize2 a b
