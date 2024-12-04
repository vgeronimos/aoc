module aoc24.day3.Domain

type Instruction =
    | Mul of int64 * int64

type Token =
    | Instruction of Instruction
    | Crap
