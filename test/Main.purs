module Test.Main where

import Prelude

import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Class.Console (log)
import Effect.Aff (launchAff_, delay)
import Test.Spec (pending, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)

import Contabil(
  Lancamento(..),
  Entrada,
  Saida,

  FluxoCaixa,

  fc
)

entradas :: Array Entrada
entradas = Lancamento <$> [
  {valor: 300.00, data: "2022-01-02"},
  {valor: 150.00, data: "2022-01-01"},
  {valor: 200.00, data: "2022-01-02"},
  {valor: 100.00, data: "2022-01-02"}
]

fluxoCaixaEsperado :: Array FluxoCaixa
fluxoCaixaEsperado = [
  {data: "2022-01-01", acumulado: 150.00, saldo: 150.00},
  {data: "2022-01-02", acumulado: 750.00, saldo: 600.00}
]



main :: Effect Unit
main = launchAff_ $ runSpec [consoleReporter] do
  -- log "🍝"
  describe "Faz o básico" do
    it "fluxo de caixa" do
      fc entradas `shouldEqual` fluxoCaixaEsperado
  describe "purescript-spec" do
    describe "Attributes" do
      it "awesome" do
        let isAwesome = true
        isAwesome `shouldEqual` true
      pending "feature complete"
    describe "Features" do
      it "runs in NodeJS" $ pure unit
      it "runs in the browser" $ pure unit
      it "supports streaming reporters" $ pure unit
      it "supports async specs" do
        res <- delay (Milliseconds 100.0) $> "Alligator"
        res `shouldEqual` "Alligator"
      it "is PureScript 0.12.x compatible" $ pure unit

  
