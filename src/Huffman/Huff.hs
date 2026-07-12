--Contagem de frequência: O algoritmo calcula quantas vezes cada caractere ou símbolo aparece no conjunto de dados.

--Construção da árvore: Cada caractere torna-se um nó na árvore. Os dois nós com as menores frequências são combinados em um novo nó pai, cuja frequência é a soma dos dois filhos. Esse processo se repete até restar apenas um nó

--Geração dos códigos: A árvore é percorrida. Geralmente, atribui-se o bit 0 para a ramificação à esquerda e 1 para a direita. A sequência de bits desde a raiz até a folha é o código do caractere

--Codificação final: Os dados originais são substituídos pelas sequências de bits geradas no dicionário

module Huffman.Huff (HuffmanTree(..), tabelaFreq, fazFolha, constroiArvore, geraCodificacao, codificaHuffman) where

import Data.List

-- arvore padrao contendo o caractere e o codigo
data HuffmanTree =
      Leaf Char Int
    | Node Int HuffmanTree HuffmanTree
    deriving (Show, Eq)

-- funcao para adicionar um caracter a lista de frequencias
addChar:: Char -> [(Char, Int)] -> [(Char, Int)]
addChar c [] = [(c, 1)]
-- caso nao base verifica o caractere na lista se encontrado incrementa sua frequencia
addChar c ((x, n):xs)
    | c == x = (x, n+1):xs
    | otherwise = (x, n):addChar c xs

tabelaFreq :: String -> [(Char, Int)]
tabelaFreq [] = []

tabelaFreq (x:xs) = addChar x (tabelaFreq xs)

peso :: HuffmanTree -> Int

peso (Leaf _ n) = n
peso (Node n _ _) = n

fazFolha ::[(Char, Int)] -> [HuffmanTree]
fazFolha [] = []

fazFolha ((c, i):xs) = Leaf c i : fazFolha xs

ordenaArbore :: [HuffmanTree] -> [HuffmanTree]
ordenaArbore = 
    sortBy arvComp
    where 
        arvComp a b = 
            compare (peso a) (peso b)


constroiArvore :: [HuffmanTree] -> HuffmanTree
constroiArvore [x] = x

constroiArvore x = 
    constroiArvore (juntado : drop 2 ordenado)
    where
        ordenado = ordenaArbore x

        primeiro = head ordenado
        segundo = ordenado !! 1

        juntado = Node (peso primeiro + peso segundo) primeiro segundo

geraCodificacao :: HuffmanTree -> String -> [(Char, String)]
geraCodificacao (Leaf c _) codigo = [(c, codigo)]

geraCodificacao (Node _ esq dir) codigo =
    geraCodificacao esq (codigo ++ "0") ++ geraCodificacao dir (codigo ++ "1")


buscaCodigiun :: Char -> [(Char,String)] -> String

buscaCodigiun c ((x, codigo):xs)
    | c == x = codigo
    |otherwise = buscaCodigiun c xs


codificaHuffman ::[(Char, String)] -> String -> String

codificaHuffman tabela texto = 
    concat (map (\c -> buscaCodigiun c tabela) texto)


main2 :: IO ()
main2 = do
    conteudo <- readFile "fatherland.txt"

    let frequencias = tabelaFreq conteudo
    let folhas = fazFolha frequencias
    let arvore = constroiArvore folhas
    let tabela = geraCodificacao arvore ""
    let textoCodificado = codificaHuffman tabela conteudo

    putStrLn "Tabela de Frequências:"
    print frequencias
    putStrLn "\nTabela de Codificação:"
    print tabela
    putStrLn "\nTexto Codificado no arquivo fatherland_encoded.txt:"
  
    writeFile "fatherland_encoded.txt" textoCodificado