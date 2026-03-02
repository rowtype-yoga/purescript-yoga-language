module Test.Main where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Language (Language)
import Data.Language as Language
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect (Effect)
import Effect.Aff (launchAff_)
import Partial.Unsafe (unsafeCrashWith)
import Test.QuickCheck (class Arbitrary)
import Test.QuickCheck.Gen (elements)
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.QuickCheck (quickCheck)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)

newtype ArbLanguage = ArbLanguage Language

instance Arbitrary ArbLanguage where
  arbitrary = ArbLanguage <$> elements nea
    where
    nea = case NEA.fromArray Language.allLanguages of
      Just a -> a
      Nothing -> unsafeCrashWith "allLanguages is empty"

main :: Effect Unit
main = launchAff_ $ runSpec [consoleReporter] do
  describe "Language" do
    it "toCode produces 2-char codes" do
      quickCheck \(ArbLanguage l) ->
        String.length (Language.toCode l) == 2

    it "fromCode <<< toCode = Just (property)" do
      quickCheck \(ArbLanguage l) ->
        Language.fromCode (Language.toCode l) == Just l

    it "fromCode rejects garbage" do
      Language.fromCode "zz" `shouldEqual` Nothing
      Language.fromCode "" `shouldEqual` Nothing

    it "allLanguages has 184 entries" do
      Array.length Language.allLanguages `shouldEqual` 184

    it "spot check known languages" do
      Language.toCode Language.English `shouldEqual` "en"
      Language.toCode Language.French `shouldEqual` "fr"
      Language.toCode Language.Japanese `shouldEqual` "ja"
      Language.fromCode "de" `shouldEqual` Just Language.German
