import AoC
import Common

main :: IO ()
main = run "day_NN/input.txt" input solve

solve :: Input -> Int
solve = sum
