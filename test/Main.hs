module Main (main) where
--import "arvore.hs"
import Huffman.Huff(HuffmanTree(..), tabelaFreq, fazFolha, constroiArvore, geraCodificacao, codificaHuffman)
import Test.Tasty
import Test.Tasty.HUnit
import ArvoreBinaria.Arvore(ABB(..),searchABB, insertABB, removeABB, tamABB, hightABB, printABB)

main :: IO ()
main = defaultMain $ testGroup "All Tests" [testABBfunctions, testHuffmanFunctions]


testHuffmanFunctions :: TestTree
testHuffmanFunctions = testGroup "Huffman functions"
    [ testCase "tabelaFreq" $ do
        let texto = "hello world"
        let frequencias = tabelaFreq texto
        frequencias @?= [('d',1),('l',3),('r',1),('o',2),('w',1),(' ',1),('e',1),('h',1)]
        
      ,testCase "fazFolha" $ do
        let frequencias = [('a', 3), ('b', 2), ('c', 1)]
        let folhas = fazFolha frequencias
        folhas @?= [Leaf 'a' 3, Leaf 'b' 2, Leaf 'c' 1]
        
      ,testCase "constroiArvore" $ do
        let folhas = [Leaf 'a' 3, Leaf 'b' 2, Leaf 'c' 1]
        let arvore = constroiArvore folhas
        let expectedArvore = Node 6 (Node 3 (Leaf 'c' 1) (Leaf 'b' 2)) (Leaf 'a' 3)
        arvore @?= expectedArvore
        
      ,testCase "geraCodificacao" $ do
        let arvore = Node 6 (Node 3 (Leaf 'c' 1) (Leaf 'b' 2)) (Leaf 'a' 3)
        let tabela = geraCodificacao arvore ""
        tabela @?= [('c', "00"), ('b', "01"), ('a', "1")]

      ,testCase "codificaHuffman" $ do
        let tabela = [('c', "00"), ('b', "01"), ('a', "1")]
        let texto = "abac"
        let codificado = codificaHuffman tabela texto
        codificado @?= "101100"
        
      ,testCase "codificaHuffman with empty string" $ do
        let tabela = [('c', "00"), ('b', "01"), ('a', "1")]
        let texto = ""
        let codificado = codificaHuffman tabela texto
        codificado @?= ""
        
    ]


testABBfunctions :: TestTree
testABBfunctions = testGroup "ABB functions"
  [ testCase "searchABB" $ do
      let tree = insertABB 5 (insertABB 3 (insertABB 7 (insertABB 1 Vazio)))
      searchABB 3 tree @?= True
      searchABB 4 tree @?= False

  , testCase "insertABB" $ do
      let tree = insertABB 5 (insertABB 3 (insertABB 7 Vazio))
      tamABB tree @?= 3

  , testCase "removeABB" $ do
      let tree = insertABB 5 (insertABB 3 (insertABB 7 Vazio))
      let newTree = removeABB 3 tree
      searchABB 3 newTree @?= False
      tamABB newTree @?= 2

  , testCase "tamABB" $ do
      let tree = insertABB 5 (insertABB 3 (insertABB 7 Vazio))
      tamABB tree @?= 3

  , testCase "hightABB" $ do
      let tree = insertABB 5 (insertABB 3 (insertABB 7 Vazio))
      hightABB tree @?= 2

  , testCase "printABB" $ do
      let tree = insertABB 5 (insertABB 3 (insertABB 7 Vazio))
      printABB tree @?= "357"
  ]