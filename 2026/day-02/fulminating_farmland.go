package main

import (
				"bufio"
				"fmt"
				"os"
				"slices"
)

func main() {
				fmt.Println(part1());
				fmt.Println(part2());
}

func part1() int {
				f, err := os.Open("input")
				if err != nil {
								panic("fopen")
				}
				defer func() {
								err := f.Close()
								if err != nil {
												panic("fclose")
								}
				}();
				scanner := bufio.NewScanner(f)
				scanner.Scan();
				l := scanner.Text();

				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				waypoints := map[rune]int{
								'r': 0,
								'o': 1,
								'y': 2,
								'g': 3,
								'b': 4,
								'v': 5,
				}

				var dist int;
				s := 'r'
				for _,c := range l {
								t := waypoints[c] - waypoints[s]
								if t < 1 {
												t += 6
								}
								dist += t
								s = c
				}

				return dist;
}

func part2() int {
				f, err := os.Open("input")
				if err != nil {
								panic("fopen")
				}
				defer func() {
								err := f.Close()
								if err != nil {
												panic("fclose")
								}
				}();
				scanner := bufio.NewScanner(f)
				scanner.Scan();
				l := []rune(scanner.Text());

				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				waypoints := map[rune]int{
								'r': 6,
								'o': 1,
								'y': 2,
								'g': 3,
								'b': 4,
								'v': 5,
				}
				slices.SortFunc(l, func(a, b rune) int {
								return waypoints[b] - waypoints[a];
				})
				var dist int;
				s := 'r'
				for _,c := range l {
								t := waypoints[c] - waypoints[s]
								if t < 1 {
												t += 6
								}
								dist += t
								s = c
				}

				return dist;
}
