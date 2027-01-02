{-# LANGUAGE OverloadedStrings #-}
-- | Describes a Django project in lines of text that start with what they tell about.
module Django.Description (describeDjango) where

import Data.List (find, sortOn, transpose)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeFileName)

import Django.Features
import Django.Models
import Django.Remarks
import Django.Routes
import Django.Site
import Django.Views
import File
import Language.Python.Project
import Language.Python.Requirements
import Language.Python.Syntax hiding (Field, kind)
import Readme

-- | Describe a project, given its name, its other files and its modules. Nothing if it
-- does not use Django.
describeDjango :: Text -> [File] -> Project -> Maybe [Text]
describeDjango directory files p
    | not (any usesDjango (projectModules p)) = Nothing
    | otherwise = Just $ concat
        [ overview directory files site models routes
        , section "app" (map (appRow site models (dependencies site)) (apps site))
        , section "model" (map modelRow models)
        , section "relation" (concatMap relationRows models)
        , section "route" (map routeRow routes)
        , concat [section kind [[partName x, location (partPath x) (partLine x), partNote x] | x <- found, partKind x == kind]
                 | kind <- ["command", "task", "signal", "middleware"]]
        , section "remark" ([[t, ""] | t <- general] ++ concatMap remarkRows (remarks site models routes)) ]
  where
    site = makeSite p
    models = modelsOf site
    routes = [(r, factsOf site (routeView r)) | r <- take maxRoutes (routesOf site)]
    found = parts site
    general = catMaybes
        [ do (version, source) <- lockedVersion "django" files
             (end, True) <- supportEnd version
             Just ("Django " <> version <> " has had no security fixes since " <> end <> " (" <> T.pack source <> ")")
        , if any (isTest . modulePath) (projectModules p) then Nothing else Just "there are no tests" ]
    remarkRows r = [[remarkText r, location (remarkPath r) (remarkLine r)]]

-- | Enough for any real project; includes can multiply.
maxRoutes :: Int
maxRoutes = 20000

usesDjango :: PythonModule -> Bool
usesDjango m = or [True | s <- topLevel m, name <- names (statement s), T.takeWhile (/= '.') name == "django"]
  where
    names s = case s of
        Import found -> map fst found
        ImportFrom 0 parent _ -> [parent]
        _ -> []

overview :: Text -> [File] -> Site -> [Model] -> [(Route, Facts)] -> [Text]
overview directory files site models routes = section' $ concat
    [ [("name", [fromMaybe directory title])]
    , [("purpose", [t, "(" <> T.pack (filePath readme) <> ")"]) | Just t <- [purpose], Just readme <- [readmeFile]]
    , [("size", [T.intercalate ", " [count (length (apps site)) "app", count (length (filter (not . isAbstract) models)) "model"
        , count (length routes) "route", count tests "test function"]])]
    , [("django", [version]) | Just version <- [djangoVersion]]
    , [("database", [T.intercalate ", " found]) | found@(_ : _) <- [databases site]]
    , [("central", [modelApp m <> "." <> modelName m, usage relations uses, fromMaybe "" (modelDoc m)])
      | (m, relations, uses) <- take 7 (importance site models), relations + uses > 0]
    , [("feature", [what, T.intercalate ", " names, examples paths]) | (what, names, paths) <- features site]
    , [("server", [host, T.pack path]) | (host, path) <- hosts site]
    , [("needs", [T.intercalate ", " (Set.toList needed)]) | not (Set.null needed)] ]
  where
    section' rows = [T.justifyLeft labelWidth ' ' label <> T.intercalate "  " (filter (not . T.null) columns) | (label, columns) <- rows] ++ [""]
    readmeFile = listToMaybe (sortOn (\f -> (length (splitDirectories (filePath f)), filePath f)) (filter isReadme files))
    (title, purpose) = maybe (Nothing, Nothing) (introduction . text) readmeFile
    djangoVersion = case lockedVersion "django" files of
        Just (version, source) -> Just (version <> maybe "" ((", security fixes until " <>) . fst) (supportEnd version) <> " (" <> T.pack source <> ")")
        Nothing -> (\r -> versions r <> " (" <> T.pack (declaredIn r) <> ")") <$> find ((== "django") . package) (concatMap requirements files)
    needed = Set.fromList [package r | f <- files, r <- requirements f]
    tests = length [() | m <- projectModules (project site), isTest (modulePath m), s <- everyStatement (moduleTree m)
                       , Function { functionName = n } <- [statement s], "test" `T.isPrefixOf` n]
    usage relations uses = "used by " <> count relations "other model" <> ", imported in " <> count uses "module"
    examples paths = T.pack (head paths) <> (if length paths > 1 then " and " <> T.pack (show (length paths - 1)) <> " more" else "")

isReadme :: File -> Bool
isReadme f = "readme" `T.isPrefixOf` T.toLower (T.pack (takeFileName (filePath f)))

appRow :: Site -> [Model] -> Map App (Map App Int) -> App -> [Text]
appRow site models used app =
    [ appLabel app, T.pack (appDirectory app), if isInstalled app then "" else "not installed"
    , case length [m | m <- models, appOf site (modelPath m) == Just app, not (isAbstract m)] of { 0 -> ""; n -> count n "model" }
    , case Map.toList (Map.findWithDefault Map.empty app used) of
        [] -> ""
        others -> "uses " <> T.intercalate ", " [appLabel other | (other, _) <- sortOn (negate . snd) others] ]

modelRow :: Model -> [Text]
modelRow m =
    [ modelApp m <> "." <> modelName m, location (modelPath m) (modelLine m), count (length (modelFields m)) "field"
    , T.intercalate ", " (modelTraits m ++ ["extends " <> T.intercalate ", " (modelParents m) | not (null (modelParents m))])
    , fromMaybe "" (modelDoc m) ]

relationRows :: Model -> [[Text]]
relationRows m = mapMaybe row (modelFields m)
  where
    row f = do
        r <- fieldRelation f
        Just [ modelApp m <> "." <> modelName m <> "." <> fieldName f, "-> " <> relatedModel r
             , relationKind r <> maybe "" (", on deletion " <>) (onDelete r) ]

routeRow :: (Route, Facts) -> [Text]
routeRow (route, facts) =
    [ if null (httpMethods facts) then "-" else T.intercalate "," (httpMethods facts), routePath route, viewName (routeView route)
    , if null (accessChecks facts) then "" else "[" <> T.intercalate ", " (accessChecks facts) <> "]" ]

location :: FilePath -> Int -> Text
location path at = T.pack path <> ":" <> T.pack (show at)

count :: Int -> Text -> Text
count n what = T.pack (show n) <> " " <> what <> (if n == 1 then "" else "s")

labelWidth :: Int
labelWidth = 12

-- | Lines of columns, each line starting with a label, and an empty line after them.
section :: Text -> [[Text]] -> [Text]
section _ [] = []
section label rows = map line rows ++ [""]
  where
    line row = T.justifyLeft labelWidth ' ' label <> T.stripEnd (T.concat (zipWith (\w c -> T.justifyLeft w ' ' c <> gap c) widths row))
    gap c = if T.null c then "" else "  "
    widths = [min 50 (maximum (map T.length column)) | column <- transpose rows]
