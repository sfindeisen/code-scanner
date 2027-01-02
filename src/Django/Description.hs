{-# LANGUAGE OverloadedStrings #-}
-- | Describes a Django project in lines of text that start with what they tell about.
module Django.Description (describeDjango, location) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (find, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeFileName)

import Django.Access
import Django.Facts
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
import Shown

-- | Describe a project, given its name, its other files and its modules, in sections.
-- Nothing if it does not use Django.
describeDjango :: Text -> [File] -> Project -> Maybe [[Shown]]
describeDjango directory files p
    | not (any usesDjango (projectModules p)) = Nothing
    | otherwise = Just $
        [ overview directory files needed site models (length routes)
        , table "app" (map (appRow site models (dependencies site)) (apps site))
        , table "model" (map modelRow models)
        , table "relation" (concatMap relationRows models)
        , table "route" (map routeRow routes) ]
        ++ [ table label [[named (partName x), location (partPath x) (partLine x), partNote x] | x <- found, partKind x == label]
           | label <- ["command", "task", "signal", "middleware"] ]
        ++ [ table "remark" ([[t, ""] | t <- general] ++ map remarkRow (remarks site models routes))
           , table "uncertain" ([[t, ""] | t <- cut] ++ map remarkRow (uncertainties site needed))
           , [ labeled "skipped" [count (length (unusedTests p)) "module" <> " that no other module uses and that look like tests, such as " <> named (T.pack first)]
             | first : _ <- [unusedTests p] ] ]
  where
    site = makeSite p
    models = modelsOf site
    (shownRoutes, others) = splitAt maxRoutes (routesOf site)
    routes = [(r, factsOf site (routeView r)) | r <- shownRoutes]
    found = parts site
    needed = Set.fromList [package r | f <- files, r <- requirements f]
    general =
        [ "Django " <> named version <> " has had no security fixes since " <> end <> " (" <> named (T.pack source) <> ")"
        | (version, source) <- djangoVersions files, Just (end, True) <- [supportEnd version] ]
        ++ ["there are no tests" | null (unusedTests p)]
    cut = [ "there are more than " <> number maxRoutes <> " routes: the others are missing here" | not (null others) ]
    remarkRow r = [remarkText r, location (remarkPath r) (remarkLine r)]

-- | Enough for any real project. A few lines can include each other any number of times.
maxRoutes :: Int
maxRoutes = 20000

usesDjango :: PythonModule -> Bool
usesDjango = any ((== "django") . T.takeWhile (/= '.')) . writtenImports

djangoVersions :: [File] -> [(Text, FilePath)]
djangoVersions = nubOrdOn fst . lockedVersions "django"

overview :: Text -> [File] -> Set.Set Text -> Site -> [Model] -> Int -> [Shown]
overview directory files needed site models routes = concat
    [ [labeled "name" [maybe (named directory) quoted title]]
    , [labeled "purpose" [quoted t, "(" <> named (T.pack (filePath readme)) <> ")"] | Just t <- [purpose], Just readme <- [readmeFile]]
    , [labeled "size" [commas [count (length (apps site)) "app", count (length (filter (not . isAbstract) models)) "model"
        , count routes "route", count tests "test function"]]]
    , map (labeled "django" . pure) django
    , [labeled "database" [commas (map named found)] | found@(_ : _) <- [databases site]]
    , [ labeled "central" [named (modelApp m <> "." <> modelName m), usage relations uses, maybe "" quoted (modelDoc m)]
      | (m, relations, uses) <- take 7 (importance site models), relations + uses > 0]
    , [labeled "feature" [what, commas (map named names), examples paths] | (what, names, paths) <- features site]
    , [labeled "server" [maybe "(computed)" named host, named (T.pack path)] | (host, path) <- hosts site]
    , [labeled "needs" [commas (map named (Set.toList needed))] | not (Set.null needed)] ]
  where
    readmeFile = listToMaybe (sortOn (\f -> (length (splitDirectories (filePath f)), filePath f)) (filter isReadme files))
    (title, purpose) = maybe (Nothing, Nothing) (introduction . text) readmeFile
    django = case djangoVersions files of
        [] -> [named (versions r) <> " (" <> named (T.pack (declaredIn r)) <> ")" | Just r <- [find ((== "django") . package) (concatMap requirements files)]]
        found -> [ named version <> maybe "" ((", security fixes until " <>) . fst) (supportEnd version) <> " (" <> named (T.pack source) <> ")"
                 | (version, source) <- found ]
    tests = length [ () | path <- unusedTests (project site), Just m <- [moduleAt (project site) path], s <- everyStatement (moduleTree m)
                   , Function { functionName = n } <- [statement s], "test" `T.isPrefixOf` n]
    usage relations uses = "used by " <> count relations "other model" <> ", imported in " <> count uses "module"
    examples paths = case paths of
        [] -> ""
        [path] -> named (T.pack path)
        path : others -> named (T.pack path) <> " and " <> number (length others) <> " more"

isReadme :: File -> Bool
isReadme f = "readme" `T.isPrefixOf` T.toLower (T.pack (takeFileName (filePath f)))

appRow :: Site -> [Model] -> Map App (Map App Int) -> App -> [Shown]
appRow site models used app =
    [ named (appLabel app), named (T.pack (appDirectory app)), if isInstalled app then "" else "not installed"
    , case Map.findWithDefault 0 app sizes of { 0 -> ""; n -> count n "model" }
    , case Map.toList (Map.findWithDefault Map.empty app used) of
        [] -> ""
        others -> "uses " <> commas [named (appLabel other) | (other, _) <- sortOn (negate . snd) others] ]
  where sizes = Map.fromListWith (+) [(a, 1) | m <- models, not (isAbstract m), Just a <- [appOf site (modelPath m)]]

modelRow :: Model -> [Shown]
modelRow m =
    [ named (modelApp m <> "." <> modelName m), location (modelPath m) (modelLine m), count (length (modelFields m)) "field"
    , commas (map named (modelTraits m) ++ ["extends " <> commas (map named (modelParents m)) | not (null (modelParents m))])
    , maybe "" quoted (modelDoc m) ]

relationRows :: Model -> [[Shown]]
relationRows m = mapMaybe row (modelFields m)
  where
    row f = do
        r <- fieldRelation f
        Just [ named (modelApp m <> "." <> modelName m <> "." <> fieldName f), "-> " <> commas (map named (relatedModels r))
             , named (relationKind r) <> maybe "" ((", on deletion " <>) . named) (onDelete r) ]

routeRow :: (Route, Facts) -> [Shown]
routeRow (route, facts) =
    [ named (T.intercalate "," (mentioned methods ++ ["*" | isOpen methods] ++ ["-" | methods == Methods [] False])), named (routePath route), viewName (routeView route)
    , case access facts of
        Proven check -> "[" <> named check <> "]"
        Claimed [] -> ""
        Claimed names -> "[unproven: " <> commas (map named names) <> "]" ]
  where methods = httpMethods facts

location :: FilePath -> Int -> Shown
location path at = named (T.pack path) <> ":" <> number at

count :: Int -> Shown -> Shown
count n what = number n <> " " <> what <> (if n == 1 then "" else "s")
