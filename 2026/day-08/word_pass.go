package main

import (
				"fmt"
				"math"
)

func main() {
				fmt.Println(part1())
				fmt.Println(part2())
}

func part1() string {
				seed := "hgvrmpqj"
        start := 1557
        length := 16

				letters := seed
				i := 1
				for len(letters) < start + length {
								sub := letters[i-1:i-1+i]
								letters += reverse(sub)
								i++
				}

				return letters[start-1:start-1+length]
}

func reverse(s string) string {
				runes := []rune(s)
				for i, j := 0, len(runes) - 1; i < j; i, j = i + 1, j - 1 {
								runes[i], runes[j] = runes[j], runes[i]
				}
				return string(runes)
}

func part2() string {
				seed := "hgvrmpqj"
        start := 1557 + 100000000000000
        length := 16

				letters := seed
				indices := make([]int, length)
				for i := 0; i < length; i++ {
								indices[i] = start + i - 1
				}

				maxIndex := indices[len(indices) - 1]
				for maxIndex > len(letters) - 1 {
								// https://en.wikipedia.org/wiki/Triangular_number#Triangular_roots_and_tests_for_triangular_numbers
								n := int(math.Ceil((math.Sqrt(float64(8 * (maxIndex + 1 - len(letters)) + 1)) - 1) / 2))
								step := (n - 1) * n / 2 + len(letters)

								maxIndex = 0;
								n--;
								for i, index := range indices {
												if index >= step {
																indices[i] = step - index + 2 * n
												}
												if indices[i] > maxIndex {
																maxIndex = indices[i]
												}
								}

				}

				res := make([]byte, len(indices))
				for i, index := range indices {
								res[i] += letters[index]
				}

				return string(res)
}
