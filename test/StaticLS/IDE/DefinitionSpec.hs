{-# LANGUAGE QuasiQuotes #-}

module StaticLS.IDE.DefinitionSpec (spec) where

import Control.Monad.IO.Class (liftIO)
import Data.IntMap.Strict qualified as IntMap
import Data.LineColRange (LineColRange (..))
import Data.Map.Strict qualified as Map
import Data.Path qualified as Path
import Data.Rope qualified as Rope
import Data.Text (Text)
import Data.Text.IO qualified as T.IO
import Database.SQLite.Simple qualified as SQL
import NeatInterpolation
import StaticLS.IDE.Definition
import StaticLS.IDE.FileWith (FileWith' (..))
import StaticLS.Monad
import StaticLS.StaticEnv.Options
import System.Directory qualified as Dir
import System.FilePath ((</>))
import Test.Hspec
import TestImport qualified as Test
import TestImport.Compilation qualified as Test
import TestImport.TestData qualified as Test

spec :: Spec
spec = do
  let check name initOpts mkPathAndPos expected = do
        it name $ do
          staticEnv <- Test.initEnvOpts initOpts
          defnLinks <- runStaticLsM staticEnv $ do
            pathAndPos@(path, _) <- liftIO mkPathAndPos
            _ <- Test.updateTestFileState path
            uncurry getDefinition pathAndPos
          expectedDefnLinks <- expected
          defnLinks `shouldBe` expectedDefnLinks
          pure ()
  pure ()

  describe "Correctly retrieves definitions" $ do
    describe "All available sources" $ do
      check
        "retrieves the myFun definition from a different module"
        Test.defaultTestStaticEnvOptions
        Test.myFunRef1TdiAndPosition
        (pure @[] <$> Test.myFunDefLocation)

  describe "Missing sources" do
    describe "Finding sources with only hie files" do
      check
        "Missing hiedb"
        Test.defaultTestStaticEnvOptions
        Test.myFunRef1TdiAndPosition
        (pure @[] <$> Test.myFunDefLocation)

      check
        "empty hiedb"
        StaticEnvOptions
          { optionHieDbPath = "./TestData/not-a-real-hiedb-file"
          , optionHieDirs = ["test/TestData/.hiefiles"]
          , optionSrcDirs = defaultStaticEnvOptions.optionSrcDirs
          , optionImmutableSrcDirs = defaultStaticEnvOptions.optionImmutableSrcDirs
          , optionHiFilesPath = "test/TestData/.hifiles"
          , provideInlays = True
          , inlayLengthCap = Just 32
          , experimentalFeatures = False
          , fourmoluCommand = Nothing
          , restartIntervalMinutes = 0
          , issueTracker = Nothing
          }
        Test.myFunRef1TdiAndPosition
        (pure @[] <$> Test.myFunDefLocation)

      check
        "it does not crash when missing all sources"
        StaticEnvOptions
          { optionHieDbPath = ""
          , optionHieDirs = []
          , optionSrcDirs = []
          , optionImmutableSrcDirs = []
          , optionHiFilesPath = ""
          , provideInlays = True
          , inlayLengthCap = Just 32
          , experimentalFeatures = False
          , fourmoluCommand = Nothing
          , restartIntervalMinutes = 0
          , issueTracker = Nothing
          }
        Test.myFunRef1TdiAndPosition
        (pure [])

  -- @0 marks the use in Use.hs, and @0 in Lib.hs marks the definition.
  let checkSeparate :: String -> Text -> Text -> Spec
      checkSeparate name lib use =
        it name $ do
          let libPath = "src/Lib.hs"
              usePath = "src/Use.hs"
          Test.setupSeparateCompilation "DefinitionSpec" [(libPath, lib), (usePath, use)] \dir sources -> do
            let marked path =
                  let (text, placeholders) = sources Map.! (dir Path.</> path)
                   in Rope.posToLineCol (Rope.fromText text) (placeholders IntMap.! 0)
            defns <- getDefinition (dir Path.</> usePath) (marked usePath)
            liftIO $ [(defn.path, defn.loc.start) | defn <- defns] `shouldContain` [(dir Path.</> libPath, marked libPath)]

  describe "Modules compiled separately" $ do
    checkSeparate
      "finds a function"
      [trimming|
      module Lib where

      foo :: Int
      @0foo = 1
      |]
      [trimming|
      module Use where

      import Lib

      bar :: Int
      bar = @0foo
      |]

    checkSeparate
      "finds the class of a method in an instance"
      [trimming|
      module Lib where

      class Shape a where
        @0area :: a -> Int
      |]
      [trimming|
      module Use where

      import Lib

      data Square = Square

      instance Shape Square where
        @0area _ = 1
      |]

    checkSeparate
      "finds a record field where a record is built"
      [trimming|
      module Lib where

      data Config = Config
        { @0port :: Int
        }
      |]
      [trimming|
      module Use where

      import Lib

      config :: Config
      config = Config {@0port = 1}
      |]

  describe "Files that hiedb points to" $ do
    let libPath = "src/Lib.hs"
        usePath = "src/Use.hs"
        lib =
          [trimming|
          module Lib where

          foo :: Int
          @0foo = 1
          |]
        use =
          [trimming|
          module Use where

          import Lib

          bar :: Int
          bar = @0foo
          |]
        markedIn sources path =
          let (text, placeholders) = sources Map.! path
           in Rope.posToLineCol (Rope.fromText text) (placeholders IntMap.! 0)

    it "prefers the workspace's file to a dependency's copy of it" $ do
      Test.setupSeparateCompilation "DefinitionSpec-copy" [(libPath, lib), (usePath, use)] \dir sources -> do
        let libAbs = dir Path.</> libPath
            useAbs = dir Path.</> usePath
        liftIO $ do
          copyDir <- Dir.makeAbsolute (".test_builds" </> "dependency-copy")
          Dir.createDirectoryIfMissing True copyDir
          T.IO.writeFile (copyDir </> "Lib.hs") (fst (sources Map.! libAbs))
          SQL.withConnection (Path.toFilePath dir </> ".hiedb") \conn ->
            SQL.execute conn "UPDATE mods SET hs_src = ? WHERE mod = 'Lib'" (SQL.Only (copyDir </> "Lib.hs"))
        defns <- getDefinition useAbs (markedIn sources useAbs)
        liftIO $ [(defn.path, defn.loc.start) | defn <- defns] `shouldBe` [(libAbs, markedIn sources libAbs)]

    it "skips a file that does not exist" $ do
      Test.setupSeparateCompilation "DefinitionSpec-missing" [(libPath, lib), (usePath, use)] \dir sources -> do
        let useAbs = dir Path.</> usePath
        liftIO $ Dir.removeFile (Path.toFilePath (dir Path.</> libPath))
        defns <- getDefinition useAbs (markedIn sources useAbs)
        liftIO $ defns `shouldBe` []
