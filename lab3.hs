-- 1.Конкатенация двух упорядоченных по возрастанию списков так, 
-- чтобы полученный список также был упорядочен по возрастанию
-- 2.Инверсия списка
-- 3.Вывод на экран элементов списка
-- 4.Сформировать для заданного списка список,
-- элементами которого являются числа,
-- задающие число вхождений каждого элемента исходного списка в этот список.
-- 5.Проверка, является ли один список подсписком другого списка,
-- причем таким, что все его элементы являются последними 
-- элементами исходного списка. 
-- Например, для двух списков [a,d,c,b,d,f,a] и [d,f,a] результат yes.
-- 6.Выделение подсписка, первым элементом которого будет заданный элемент
-- 7.Удаление повторяющихся элементов списка с сохранением порядка.

module Main where

import Data.List (nub)

--номер 1
mergeSort :: Ord a => [a] -> [a] -> [a]
mergeSort [] ys = ys
mergeSort xs [] = xs
mergeSort xxs@(x:xs) yys@(y:ys)
  | x < y     = x : mergeSort xs  yys
  | x > y     = y : mergeSort xxs ys
  | otherwise = x : mergeSort xs  ys

--номер 2
reverseList []     = []
reverseList (x:xs) = reverseList xs ++ [x]

--номер 3
printElements :: Show a => [a] -> IO ()
printElements = mapM_ print

--номер 4 хз если нормальное множество то такого не надо
countIn :: Eq a => a -> [a] -> Int
countIn e []     = 0
countIn e (x:xs) = if e == x then 1 + countIn e xs else countIn e xs

сounter :: Eq a => [a] -> [Int]
сounter xs = map (\x -> countIn x xs) xs

--номер 5
isSuffix :: Eq a => [a] -> [a] -> Bool
isSuffix ys xs =
  let n = length ys
      m = length xs
  in n <= m && ys == drop (m - n) xs

--номер 6
fromElement :: Eq a => a -> [a] -> Maybe [a]
fromElement _ [] = Nothing
fromElement e all@(x:xs)
  | x == e    = Just all
  | otherwise = fromElement e xs

--номер 7
removeDuplicates :: Eq a => [a] -> [a]
removeDuplicates = nub

-- ========================
main :: IO ()
main = do
  putStrLn "номер 1"
  print $ mergeSort [1,3,5,7] [2,4,6,8]
  print $ mergeSort [1,2,3]   [2,3,4]

  putStrLn "\nномер 2"
  print $ reverseList [1,2,3,4]

  putStrLn "\nномер 3"
  printElements [10,20,30]

  putStrLn "\nномер 4"
  print $ сounter "abcabcab"

  putStrLn "\nномер 5"
  print $ isSuffix "dfa" "adcbdfa"
  print $ isSuffix "dfa" "adcbdfadfe"
  print $ isSuffix "xyz" "xy"

  putStrLn "\nномер 6"
  print $ fromElement 'b' "aabbcc"
  print $ fromElement 'z' "aabbcc"

  putStrLn "\nномер 7"
  print $ removeDuplicates [1,2,2,3,1,4,3,5]
