module System.IO.GPIOD.LineRequestSpec where

import Control.Monad
import Control.Concurrent
import Control.Exception
import Control.Monad.IO.Class
import System.Mem
import System.Timeout
import Test.Hspec
import Test.Hspec.Hedgehog

import System.IO.GPIOD.Chip
import System.IO.GPIOD.Line (lookupLineByName, lookupChipLineByName)
import System.IO.GPIOD.LineRequest
import System.IO.GPIOD.LineRequest.EdgeDetection
import System.IO.GPIOD.ReservedLine
import System.IO.GPIOD.TestUtils
import qualified System.IO.GPIOD.Gen as Gen

main :: IO ()
main = hspec spec

spec :: Spec
spec = do

  around withSim $ do

    it "reserves a line for input" $ \di -> do
      line <- simGetLineByName di "daphne"
      let req = inputRequest "test-input-consumer"
      request line req >>= \case
        Left err -> error $ show err
        Right reservedLine -> release reservedLine
      () `shouldBe` ()

    it "reserves a line for output" $ \di -> do
      line <- simGetLineByName di "daphne"
      let req = outputRequest "test-output-consumer" Low
      request line req >>= \case
        Left err -> error $ show err
        Right reservedLine -> release reservedLine
      () `shouldBe` ()

    it "reserves a line for events" $ \di -> do
      line <- simGetLineByName di "daphne"
      let req = eventsRequest "test-events-consumer"
      request line (req :: LineRequest ('Events 'BothEdges)) >>= \case
        Left err -> error $ show err
        Right reservedLine -> release reservedLine
      () `shouldBe` ()

    it "reserves a line twice" $ \di -> do
      line <- simGetLineByName di "daphne"
      let req = outputRequest "test-output-consumer" Low
      request line req >>= \case
        Left err -> error $ show err
        Right reservedLine -> release reservedLine
      request line req >>= \case
        Left err -> error $ show err
        Right reservedLine -> release reservedLine
      () `shouldBe` ()

    it "keeps a line reserved when an earlier reservation is garbage collected" \di -> do
      line <- simGetLineByName di "daphne"
      let req = inputRequest "test-input-consumer"
      ensureRight (request line req) >>= release
      rl <- ensureRight $ request line req
      performMajorGC
      threadDelay 100000
      getValue rl `shouldReturn` Right Low
      release rl

    it "reserves a line with any input LineRequest" \di -> hedgehog do
      req <- forAll Gen.inputRequest
      liftIO $ do
        line <- simGetLineByName di "daphne"
        rl <- ensureRight $ request line req
        release rl

    it "reserves a line with any output LineRequest" \di -> hedgehog do
      req <- forAll Gen.outputRequest
      liftIO $ do
        line <- simGetLineByName di "daphne"
        rl <- ensureRight $ request line req
        release rl

    it "reserves a line with any event LineRequest" \di -> hedgehog do
      req :: LineRequest ('Events 'BothEdges) <- forAll Gen.eventsRequest
      liftIO $ do
        line <- simGetLineByName di "daphne"
        rl <- ensureRight $ request line req
        release rl

    it "reserves a line for input and then reads a value from it" \di -> do
      line <- simGetLineByName di "daphne"
      let req = (inputRequest "test-input-consumer")
            { bias = Just PullDown
            }
      ensureRight $ withReservedLine line req $ \rl -> do
        getValue rl `shouldReturn` Right Low
        setSimLinePullByName di "daphne" High
        getValue rl `shouldReturn` Right High

    it "reserves a line for events and then reads a value from it" \di -> do
      line <- simGetLineByName di "daphne"
      let req :: LineRequest ('Events 'BothEdges)
          req = eventsRequest "test-events-consumer"
      ensureRight $ withReservedLine line req $ \rl -> do
        getValue rl `shouldReturn` Right Low

    it "reserves a line for output and then writes a value to it" \di -> do
      line <- simGetLineByName di "daphne"
      let req = outputRequest "test-output-consumer" Low
      ensureRight $ withReservedLine line req $ \rl -> do
        getSimLinePullByName di "daphne" `shouldReturn` Low
        setValue rl High `shouldReturn` Right ()
        getSimLinePullByName di "daphne" `shouldReturn` High

    it "reserves a line for events and then registers a listener to it" \_di -> do
      line <- ensureRightJust $ lookupLineByName "daphne"
      let req :: LineRequest ('Events 'BothEdges)
          req = eventsRequest "test-events-consumer"
      ensureRight $ withReservedLine line req $ \rl -> do
        eh <- watchLineEvents (\_ -> pure ()) rl
        unregisterEventHandler eh

      () `shouldBe` ()

    it "rethrows an exception from a listener in the calling thread" \di -> do
      line <- simGetLineByName di "daphne"
      let req :: LineRequest ('Events 'BothEdges)
          req = eventsRequest "test-events-consumer"
      ensureRight $ withReservedLine line req $ \rl -> do
        _eh <- watchLineEvents (\_ -> throwIO $ userError "listener") rl
        (setSimLinePullByName di "daphne" High >> threadDelay 5000000)
          `shouldThrow` anyException

    it "keeps an exception from an unlinked listener out of the calling thread" \di -> do
      line <- simGetLineByName di "daphne"
      let req :: LineRequest ('Events 'BothEdges)
          req = eventsRequest "test-events-consumer"
      ensureRight $ withReservedLine line req $ \rl -> do
        eh <- watchLineEventsUnlinked (\_ -> throwIO $ userError "listener") rl
        setSimLinePullByName di "daphne" High
        threadDelay 100000
        getValue rl `shouldReturn` Right High
        timeout 5000000 (waitEventHandler eh) `shouldThrow` anyIOException
