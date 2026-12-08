package main

import (
				"fmt"
)

func main() {
				fmt.Println(part1())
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
