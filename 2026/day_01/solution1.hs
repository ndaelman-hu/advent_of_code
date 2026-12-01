import AoC
import Common

main :: IO ()
main = run "day_01/input.txt" input solve

solve :: Input -> Int
solve = sum
