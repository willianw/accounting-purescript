module Test.Main where

import Prelude

import Data.Either (Either(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (launchAff_, delay)
import Effect.Class.Console (log)
import Test.Spec (pending, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)

import AcessoJSON (parse)
import Contabil (Lancamento(..), Entrada, Saida, FluxoCaixa, fc)


entradasJson :: String
entradasJson = """
[
  {"valor": 300.00, "data": "2022-01-02", "pago": true},
  {"valor": 150.00, "data": "2022-01-01", "pago": true},
  {"valor": 200.00, "data": "2022-01-02", "pago": true},
  {"valor": 100.00, "data": "2022-01-02", "pago": true}
]
"""

entradas :: Array Entrada
entradas = Lancamento <$> [
  {valor: 300.00, data: "2022-01-02", pago: true},
  {valor: 150.00, data: "2022-01-01", pago: true},
  {valor: 200.00, data: "2022-01-02", pago: true},
  {valor: 100.00, data: "2022-01-02", pago: true}
]

saidas :: Array Saida
saidas = Lancamento <$> [
  {valor: 10.00, data: "2022-01-02", pago: true},
  {valor: 20.00, data: "2022-01-01", pago: true},
  {valor: 30.00, data: "2022-01-02", pago: true},
  {valor: 40.00, data: "2022-01-02", pago: true}
]

fluxoCaixaEsperado :: Array FluxoCaixa
fluxoCaixaEsperado = [
  {data: "2022-01-01", acumulado: 130.00, saldo: 130.00},
  {data: "2022-01-02", acumulado: 650.00, saldo: 520.00}
]



main :: Effect Unit
main = launchAff_ $ runSpec [consoleReporter] do
  -- log "🍝"
  describe "Faz os Cálculos" do
    describe "Fluxo de Caixa" do
      it "fluxo de caixa" do
        fc entradas saidas `shouldEqual` fluxoCaixaEsperado
      pending "Completar os outros cálculos"
  describe "Lê e retorna JSON" do
    it "Importa JSON" do
      let leitura = parse entradasJson :: Either String (Array Lancamento)
      let result = case leitura of
            Left _ -> []
            Right x -> x
      result `shouldEqual` entradas
    it "awesome" do
      let isAwesome = true
      isAwesome `shouldEqual` true
    describe "Features" do
      it "runs in the browser" $ pure unit

  
