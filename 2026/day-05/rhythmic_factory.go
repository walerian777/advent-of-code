package main

import (
				"fmt"
				"strconv"
				"strings"
)

func main() {
				fmt.Println(part1())
				fmt.Println(part2())
}

type Op func(string) string

type Calc struct {
				op Op
				v string
}

func part1() int {
				var fns []Op
				fns = append(fns,
								// [1->9]
								func(s string) string {
												return strings.ReplaceAll(s, "1", "9")
								},
								// [oct]
								func(s string) string {
												n, err := strconv.Atoi(s)
												if err != nil {
																panic("strconv")
												}
												return fmt.Sprintf("%o", n)
								},
								// [*9]
								func(s string) string {
												n, err := strconv.Atoi(s)
												if err != nil {
																panic("strconv")
												}
												return fmt.Sprintf("%d", n * 9)
								},
								// [3]
								func(s string) string {
												if s == "0" {
																return "3"
												}
												return s + "3"
								},
								// [0->9]
								func(s string) string {
												return strings.ReplaceAll(s, "0", "9")
								},
								// [bksp]
								func(s string) string {
												if len(s) == 1 {
																return "0"
												}
												return s[:len(s) - 1]
								},
								// [/2]
								func(s string) string {
												n, err := strconv.Atoi(s)
												if err != nil {
																panic("strconv")
												}
												return fmt.Sprintf("%d", n / 2)
								},
								// [*8]
								func(s string) string {
												n, err := strconv.Atoi(s)
												if err != nil {
																panic("strconv")
												}
												return fmt.Sprintf("%d", n * 8)
								},
								// [7]
								func(s string) string {
												if s == "0" {
																return "7"
												}
												return s + "7"
								},
				)

				vars := variationsWithReps(fns, 3)
				nums := make(map[string]struct{})

				for _, v := range vars {
								val := "0"
								for _, fn := range v {
												val = fn(val)
								}
								nums[val] = struct{}{}
				}

				sum := 0
				for s := range nums {
								n, err := strconv.Atoi(s)
								if err != nil {
												panic("strconv")
								}
								sum += n
				}

				return sum;
}

func variationsWithReps(fns []Op, k int) [][]Op {
				var variations [][]Op
				curr := make([]Op, k)

				var gen func(int)
				gen = func(pos int) {
								if pos == k {
												combination := append([]Op(nil), curr...)
												variations = append(variations, combination)
												return
								}
								for _, fn := range fns {
												curr[pos] = fn
												gen(pos + 1)
								}
				}

				gen(0)
				return variations
}

func part2() int {
				var fns []Op
				fns = append(fns,
								// [1->9]
								func(s string) string {
												return strings.ReplaceAll(s, "1", "9")
								},
								// [oct]
								func(s string) string {
												n, err := strconv.Atoi(s)
												if err != nil {
																panic("strconv")
												}
												return fmt.Sprintf("%o", n)
								},
								// [*9]
								func(s string) string {
												n, err := strconv.Atoi(s)
												if err != nil {
																panic("strconv")
												}
												return fmt.Sprintf("%d", n * 9)
								},
								// [3]
								func(s string) string {
												if s == "0" {
																return "3"
												}
												return s + "3"
								},
								// [0->9]
								func(s string) string {
												return strings.ReplaceAll(s, "0", "9")
								},
								// [bksp]
								func(s string) string {
												if len(s) == 1 {
																return "0"
												}
												return s[:len(s) - 1]
								},
								// [/2]
								func(s string) string {
												n, err := strconv.Atoi(s)
												if err != nil {
																panic("strconv")
												}
												return fmt.Sprintf("%d", n / 2)
								},
								// [*8]
								func(s string) string {
												n, err := strconv.Atoi(s)
												if err != nil {
																panic("strconv")
												}
												return fmt.Sprintf("%d", n * 8)
								},
								// [7]
								func(s string) string {
												if s == "0" {
																return "7"
												}
												return s + "7"
								},
				)

				nums := make(map[string]struct{})
				var calcs []Calc
				for _, fn := range fns {
								calcs = append(calcs, Calc{fn, "0"})
				}
				for len(calcs) > 0 {
								c := calcs[0]
								calcs = calcs[1:]

								val := c.op(c.v)
								if len(val) > 4 {
												continue
								}
								if _, ok := nums[val]; ok {
												continue
								}
								nums[val] = struct{}{}
								for _, fn := range fns {
												calcs = append(calcs, Calc{fn, val})
								}

				}

				sum := 0
				for s := range nums {
								n, err := strconv.Atoi(s)
								if err != nil {
												panic("strconv")
								}
								sum += n
				}

				return sum;
}
