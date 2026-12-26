module Distribution.Server.Features.Core.Types (
    AddPackageError(..)
  , judgePackageAddition
  ) where

import Data.List (dropWhileEnd)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

import Distribution.Package
import Distribution.Version (Version, alterVersion)

import Distribution.Server.Users.Types (UserId)
import Distribution.Server.Users.UserIdSet (UserIdSet)
import qualified Distribution.Server.Users.UserIdSet as UserIdSet

-- | Why a package version was not added.
data AddPackageError
  = NotPackageMaintainer
    -- ^ The package exists, or its name already has maintainers, and the
    -- uploader is not one of them.
  | PackageVersionExists
    -- ^ This package version already exists.
  | PackageVersionExistsModuloZeros
    -- ^ A version that differs only in trailing zeros already exists.
  | PackageNameCaseClash [PackageName]
    -- ^ The package is new, and its name equals those of these packages modulo
    -- case, none of which the uploader maintains.
  deriving (Eq, Show)

-- | Whether the user may add a package version, given the maintainers and the
-- existing versions of the packages whose name equals its name modulo case.
judgePackageAddition :: UserId -> Map PackageName UserIdSet -> Set PackageId -> PackageId
                     -> Either AddPackageError ()
judgePackageAddition uid maintainers neighbours pkgid
  | (exists || not (UserIdSet.null (maintainersOf name))) && not (maintains name)
  = Left NotPackageMaintainer
  | pkgid `Set.member` neighbours
  = Left PackageVersionExists
  | normaliseVersion (packageVersion pkgid) `Set.member` Set.map (normaliseVersion . packageVersion) versions
  = Left PackageVersionExistsModuloZeros
  | not exists && not (null clashes) && not (any maintains clashes)
  = Left (PackageNameCaseClash clashes)
  | otherwise
  = Right ()
  where
    name     = packageName pkgid
    versions = Set.filter ((== name) . packageName) neighbours
    exists   = not (Set.null versions)
    clashes  = Set.toList (Set.map packageName neighbours)

    maintainersOf n = Map.findWithDefault UserIdSet.empty n maintainers
    maintains n     = uid `UserIdSet.member` maintainersOf n

    normaliseVersion :: Version -> Version
    normaliseVersion = alterVersion n
      where
        n vs' = case dropWhileEnd (== 0) vs' of
            []   -> [0]
            vs'' -> vs''
