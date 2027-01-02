{-# LANGUAGE OverloadedStrings #-}
-- | The settings and the apps of a Django project.
module Django.Site
    ( App (..), Site (..), appOf, apps, calledName, classValues, dependencies, lastPart, makeSite, setting, stringsIn
    , stringSetting
    ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeBaseName, takeDirectory, takeFileName)

import Language.Python.Project
import Language.Python.Syntax

data Site = Site
    { project :: Project
    , settingModules :: [PythonModule]
    , appsByDirectory :: Map FilePath App
    , externalApps :: [Text]            -- ^ the other names in INSTALLED_APPS
    }

data App = App { appLabel :: !Text, appDirectory :: !FilePath, isInstalled :: !Bool }
    deriving (Eq, Ord, Show)

makeSite :: Project -> Site
makeSite p = site { appsByDirectory = Map.union installed others, externalApps = external }
  where
    site = Site p (findSettings p) Map.empty []
    names = [(m, name) | (m, e) <- setting site "INSTALLED_APPS", name <- stringsIn p m e]
    found = [(name, appFrom p m name) | (m, name) <- names]
    installed = Map.fromList [(appDirectory app, app) | (_, Just app) <- found]
    external = Set.toList (Set.fromList [name | (name, Nothing) <- found])
    others = Map.fromList
        [ (d, App (labelIn p d (lastPart (T.pack d))) d False)
        | m <- projectModules p, let d = takeDirectory (modulePath m), takeFileName d /= "models"
        , takeFileName (modulePath m) `elem` ["models.py", "apps.py"] ]

-- | The apps in the project, by directory.
apps :: Site -> [App]
apps = Map.elems . appsByDirectory

-- | The modules that hold settings. Star imports extend settings for one environment.
findSettings :: Project -> [PythonModule]
findSettings p = sortOn (\m -> (isForDevelopment m, modulePath m)) (filter isSettings (projectModules p))
  where
    isSettings m = any holdsSettings (m : starModules p m)
    holdsSettings m = any (`Map.member` scope m) ["INSTALLED_APPS", "ROOT_URLCONF", "MIDDLEWARE", "DATABASES"]
    -- Judging by the name, so it only affects the order.
    isForDevelopment m = any (`T.isInfixOf` T.toLower (T.pack (takeBaseName (modulePath m)))) ["dev", "local", "test", "debug", "example"]

-- | All values given to a setting, with their modules.
setting :: Site -> Text -> [(PythonModule, Expr)]
setting site name = [(m, e) | m <- settingModules site, e <- valuesOf (Map.findWithDefault [] name (scope m))]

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
        (m', s) <- listToMaybe (concatMap (definitions p) (locate p m name))
        let strings attr = [v | Expr _ (Str v) <- classValues attr m' s]
            package = fromMaybe (dottedName p (takeDirectory (modulePath m') `inside` "__init__.py")) (listToMaybe (strings "name"))
            d = fromMaybe (takeDirectory (modulePath m')) (packageDirectory p m' package)
        Just (App (fromMaybe (lastPart package) (listToMaybe (strings "label"))) d True)

-- | The label that the configuration of an app sets, or a default.
labelIn :: Project -> FilePath -> Text -> Text
labelIn p d standard = fromMaybe standard $ listToMaybe
    [label | Just m <- [moduleAt p (d `inside` "apps.py")], s <- classes m, Expr _ (Str label) <- classValues "label" m s]

-- | The last part of a dotted name or a path.
lastPart :: Text -> Text
lastPart = T.takeWhileEnd (`notElem` ['.', '/'])

-- | What the body of a class assigns to a name.
classValues :: Text -> PythonModule -> Stmt -> [Expr]
classValues name m s = valuesOf (Map.findWithDefault [] name (classBindings m s))

-- | The full name of what an expression refers to, if that is certain to be one thing
-- outside the project, as in "django.urls.path".
calledName :: Site -> PythonModule -> Expr -> Text
calledName site m f = case targets (project site) m f of
    [Outside n] -> n
    _ -> ""

-- | The app that a file belongs to: the innermost one around it.
appOf :: Site -> FilePath -> Maybe App
appOf site path = listToMaybe (mapMaybe (`Map.lookup` appsByDirectory site) (enclosing path))

-- | For each app, the other apps whose code it imports, and in how many modules.
dependencies :: Site -> Map App (Map App Int)
dependencies site = Map.fromListWith (Map.unionWith (+))
    [ (user, Map.fromList [(used, 1) | used <- Set.toList usedApps])
    | m <- projectModules (project site), Just user <- [appOf site (modulePath m)]
    , let usedApps = Set.delete user (Set.fromList (mapMaybe (appOf site) (concatMap file (importedNames (project site) m))))
    , not (Set.null usedApps) ]
  where
    file t = case t of
        Object p _ -> [p]
        ModuleAt p -> [p]
        _ -> []
