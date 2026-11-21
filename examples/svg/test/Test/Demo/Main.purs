module Test.Demo.Main (main) where

import Prelude

import Data.Foldable (for_)
import Data.Tuple.Nested ((/\))
import Demo.Graphs (demos, graphOf, measuredLabels)
import Demo.Outline (Rim(..), outlineY, touchOutlines)
import Demo.Route (routePath)
import Effect (Effect)
import Effect.Aff (launchAff_)
import LayeredLayout (defaultConfig, layout)
import LayeredLayout.Graph (Shape(..))
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  describe "demo graphs" do
    for_ demos \demo -> it (demo.file <> " lays out without overlaps") do
      let result = layout defaultConfig { edgeLabels = measuredLabels demo } (graphOf demo)
      result.metrics.nodeOverlapCount `shouldEqual` 0

  describe "outlines" do
    it "meets a rectangle at its box" do
      outlineY (box Rectangle) 10.0 Top `shouldEqual` 0.0
      outlineY (box Rectangle) 10.0 Bottom `shouldEqual` 20.0

    it "meets a diamond at its tips and halfway down its sides" do
      outlineY (box Diamond) 20.0 Top `shouldEqual` 0.0
      outlineY (box Diamond) 30.0 Top `shouldEqual` 5.0
      outlineY (box Diamond) 10.0 Bottom `shouldEqual` 15.0

    it "draws ellipses as pills: flat in the middle, round at the caps" do
      outlineY (box Ellipse) 20.0 Top `shouldEqual` 0.0
      outlineY (box Ellipse) 30.0 Bottom `shouldEqual` 20.0
      outlineY (box Ellipse) 0.0 Top `shouldEqual` 10.0

    it "puts a cloud's bumps inside its box above a flat bottom" do
      outlineY (box Cloud) 20.0 Top `shouldSatisfy` (\y -> y >= 0.0 && y < 10.0)
      outlineY (box Cloud) 20.0 Bottom `shouldEqual` 20.0

    it "stretches vertical route ends into a diamond" do
      let route = [ (30.0 /\ -10.0), (30.0 /\ 0.0) ]
      touchOutlines (box Rectangle) (box Diamond) route `shouldEqual` [ (30.0 /\ -10.0), (30.0 /\ 5.0) ]

    it "leaves horizontal route ends alone" do
      let route = [ (-10.0 /\ 10.0), (0.0 /\ 10.0) ]
      touchOutlines (box Rectangle) (box Diamond) route `shouldEqual` route

  describe "routes" do
    it "rounds the bend between two runs" do
      routePath [ (0.0 /\ 0.0), (0.0 /\ 20.0), (20.0 /\ 20.0) ] [] `shouldEqual` "M0.0,0.0 L0.0,14.0 Q0.0,20.0 6.0,20.0 L20.0,20.0"

    it "hops over a line jump" do
      routePath [ (0.0 /\ 0.0), (40.0 /\ 0.0) ] [ (20.0 /\ 0.0) ] `shouldEqual` "M0.0,0.0 L15.0,0.0 A5.0,5.0 0 0 1 25.0,0.0 L40.0,0.0"
  where
  box shape = { shape, x: 0.0, y: 0.0, w: 40.0, h: 20.0 }
