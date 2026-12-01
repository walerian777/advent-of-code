package main

import (
				"bufio"
				"fmt"
				"os"
				"slices"
				"strconv"
)

func main() {
				fmt.Println(part1())
				fmt.Println(part2())
}

func part1() int {
				file, err := os.Open("input")
				if err != nil {
								panic("open file")
				}

				defer func() {
								err := file.Close()
								if err != nil {
												panic("close file")
								}
				}()

				scanner := bufio.NewScanner(file)
				tally := make(map[int]int)

				for scanner.Scan() {
								l := scanner.Text()
								v, err := strconv.Atoi(l)
								if err != nil {
												panic("convert to int")
								}
								tally[v]++
				}

				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				var pairs [][2]int
				for k, v := range tally {
								pairs = append(pairs, [2]int{k, v})
				}
				slices.SortFunc(pairs, func(a, b [2]int) int {
								return b[1] - a[1];
				})

				return pairs[0][0] * pairs[1][0] * pairs[2][0]
}

func part2() int {
				file, err := os.Open("input")
				if err != nil {
								panic("open file")
				}

				defer func() {
								err := file.Close()
								if err != nil {
												panic("close file")
								}
				}()

				scanner := bufio.NewScanner(file)
				tally := make(map[int]int)

				for scanner.Scan() {
								l := scanner.Text()
								v, err := strconv.Atoi(l)
								if err != nil {
												panic("convert to int")
								}
								tally[v]++
				}

				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				var pairs [][2]int
				for k, v := range tally {
								pairs = append(pairs, [2]int{k, v})
				}
				slices.SortFunc(pairs, func(a, b [2]int) int {
								return a[1] - b[1];
				})

				return pairs[0][0] * pairs[1][0] * pairs[2][0]
}
