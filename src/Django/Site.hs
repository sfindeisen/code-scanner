{-# LANGUAGE OverloadedStrings #-}
-- | The settings and the apps of a Django project.
module Django.Site
    ( App (..), Site (..), appOf, classValues, codeModules, dependencies, isDebugging, makeSite, setting
    , stringsIn, stringSetting
    ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeBaseName, takeDirectory, takeFileName, (</>))

import Language.Python.Project
import Language.Python.Syntax

data Site = Site
    { project :: Project
    , settingModules :: [PythonModule]
    , apps :: [App]                     -- ^ those in the project, by directory
    , externalApps :: [Text]            -- ^ the other names in INSTALLED_APPS
    }

data App = App { appLabel :: !Text, appDirectory :: !FilePath, isInstalled :: !Bool }
    deriving (Eq, Ord, Show)

makeSite :: Project -> Site
makeSite p = site { apps = Map.elems (Map.union installed others), externalApps = external }
  where
    site = Site p (findSettings p) [] []
    names = [(m, name) | (m, e) <- setting site "INSTALLED_APPS", name <- stringsIn p m e]
    found = [(name, appFrom p m name) | (m, name) <- names]
    installed = Map.fromList [(appDirectory app, app) | (_, Just app) <- found]
    external = Set.toList (Set.fromList [name | (name, Nothing) <- found])
    others = Map.fromList
        [ (d, App (labelIn p d (lastPart (T.pack d))) d False)
        | m <- codeModules p, let d = takeDirectory (modulePath m), takeFileName d /= "models"
        , takeFileName (modulePath m) == "models.py" || takeFileName (modulePath m) == "apps.py" ]

-- | The modules that hold settings. Star imports extend settings for one environment.
findSettings :: Project -> [PythonModule]
findSettings p = sortOn (\m -> (isDebugging m, modulePath m)) (Map.elems (grow direct))
  where
    candidates = codeModules p
    direct = Map.fromList
        [ (modulePath m, m) | m <- candidates
        , any (not . null . valuesOf m) ["INSTALLED_APPS", "ROOT_URLCONF", "MIDDLEWARE", "DATABASES"] ]
    grow known
        | Map.size known' == Map.size known = known
        | otherwise = grow known'
      where known' = Map.union known $ Map.fromList
                [(modulePath m, m) | m <- candidates, any (`Map.member` known) (starTargets p m)]

starTargets :: Project -> PythonModule -> [FilePath]
starTargets p m = [path | ModuleAt path <- starModules p m]

-- | Whether settings are, by their name, for development or tests only.
isDebugging :: PythonModule -> Bool
isDebugging m = name == "ci" || any (`T.isInfixOf` name) ["dev", "local", "test", "debug", "example"]
  where name = T.toLower (T.pack (takeBaseName (modulePath m)))

-- | All values given to a setting, with their modules. Those for production come first.
setting :: Site -> Text -> [(PythonModule, Expr)]
setting site name = [(m, e) | m <- settingModules site, e <- valuesOf m name]

stringSetting :: Site -> Text -> [Text]
stringSetting site name = [s | (_, Expr _ (Str s)) <- setting site name]

-- | The strings in a list, also in parts that are only added under some condition.
stringsIn :: Project -> PythonModule -> Expr -> [Text]
stringsIn p m e = [s | (_, v) <- elements p m e, Expr _ (Str s) <- everyExpression [v]]

-- | The app in the project that an entry of INSTALLED_APPS names, by its package or
-- by its configuration class.
appFrom :: Project -> PythonModule -> Text -> Maybe App
appFrom p m name = case packageDirectory p m name of
    Just d -> Just (App (labelIn p d (lastPart name)) d True)
    Nothing -> do
        (m', s) <- locate p m name >>= definitions p
        let strings attr = [v | Expr _ (Str v) <- classValues attr s]
            package = fromMaybe (dottedName p (takeDirectory (modulePath m') </> "__init__.py")) (listToMaybe (strings "name"))
            d = fromMaybe (takeDirectory (modulePath m')) (packageDirectory p m' package)
        Just (App (fromMaybe (lastPart package) (listToMaybe (strings "label"))) d True)

-- | The label that the configuration of an app sets, or a default.
labelIn :: Project -> FilePath -> Text -> Text
labelIn p d standard = fromMaybe standard $ listToMaybe
    [ label | m <- projectModules p, modulePath m == d </> "apps.py", s <- topLevel m
    , Expr _ (Str label) <- classValues "label" s ]

-- | The last part of a dotted name or a path.
lastPart :: Text -> Text
lastPart = T.takeWhileEnd (`notElem` ['.', '/'])

-- | What the body of a class assigns to a name.
classValues :: Text -> Stmt -> [Expr]
classValues name s = case statement s of
    Class { classBody = body } -> [v | Stmt _ part <- body, v <- assignedIn part]
    _ -> []
  where
    assignedIn part = case part of
        Assign targets v | name `elem` [n | Expr _ (Name n) <- targets] -> [v]
        AnnotatedAssign (Expr _ (Name n)) _ (Just v) | n == name -> [v]
        _ -> []

-- | The modules of the application itself, without tests and migrations.
codeModules :: Project -> [PythonModule]
codeModules = filter (\m -> not (isTest (modulePath m) || isMigration (modulePath m))) . projectModules
  where isMigration = any (`elem` ["migrations", "south_migrations"]) . splitDirectories

-- | The app that a file belongs to: the innermost one around it.
appOf :: Site -> FilePath -> Maybe App
appOf site path = listToMaybe $ sortOn (Down . length . splitDirectories . appDirectory)
    [app | app <- apps site, splitDirectories (appDirectory app) `isPrefix` splitDirectories path]
  where isPrefix a b = take (length a) b == a

-- | For each app, the other apps whose code it imports, and in how many modules.
dependencies :: Site -> Map App (Map App Int)
dependencies site = Map.fromListWith (Map.unionWith (+))
    [ (user, Map.fromList [(used, 1) | used <- Set.toList usedApps])
    | m <- codeModules (project site), Just user <- [appOf site (modulePath m)]
    , let usedApps = Set.delete user $ Set.fromList $ mapMaybe (appOf site)
            [modulePath m' | t <- importedNames (project site) m, isJust (located (project site) t)
                           , Just m' <- [located (project site) t]]
    , not (Set.null usedApps) ]
