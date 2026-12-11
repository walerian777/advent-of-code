package main

import (
				"bufio"
				"cmp"
				"fmt"
				"os"
				"slices"
				"strconv"
				"strings"
)

func main() {
				fmt.Println(part1())
				fmt.Println(part2())
}

func part1() int {
				f, err := os.Open("input")
				if err != nil {
								panic("fopen")
				}
				defer func() {
								if err := f.Close(); err != nil {
												panic("fclose")
								}
				}()
				scanner := bufio.NewScanner(f)
				acc := 2026

				for scanner.Scan() {
								l := scanner.Text()
								parts := strings.Split(l, " ")
								if len(parts) == 9 {
												comparator := parts[7]
												cond, err := strconv.Atoi(parts[8])
												if err != nil {
																panic("strconv")
												}
												if comparator == ">" {
																if !(acc > cond) {
																				continue
																}
												} else if comparator == "<" {
																if !(acc < cond) {
																				continue
																}
												} else {
																panic("unknown comparator")
												}
								}
								operator := parts[3]
								if operator == "+" {
												v, err := strconv.Atoi(parts[4])
												if err != nil {
																panic("strconv")
												}
												acc += v
								} else if operator == "-" {
												v, err := strconv.Atoi(parts[2])
												if err != nil {
																panic("strconv")
												}
												acc = v - acc
								} else {
												panic("uknown operator")
								}

				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				return acc
}

type Range struct {
				from, to int
}

func part2() int {
				f, err := os.Open("input")
				if err != nil {
								panic("fopen")
				}
				defer func() {
								if err := f.Close(); err != nil {
												panic("fclose")
								}
				}()
				scanner := bufio.NewScanner(f)

				var lines []string
				for scanner.Scan() {
								l := scanner.Text()
								lines = append(lines, l)
				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}
				var ranges []Range
				ranges = append(ranges, Range{2026, 2026})
				for i := len(lines) - 1; i >= 0 ; i-- {
								var rs []Range
								l := lines[i]
								parts := strings.Split(l, " ")
								var comparator string
								var cond int
								if len(parts) == 9 {
												comparator = parts[7]
												cond, err = strconv.Atoi(parts[8])
												if err != nil {
																panic("strconv")
												}
								}
								operator := parts[3]
								var v int
								if operator == "+" {
												v, err = strconv.Atoi(parts[4])
												if err != nil {
																panic("strconv")
												}
								} else if operator == "-" {
												v, err = strconv.Atoi(parts[2])
												if err != nil {
																panic("strconv")
												}
								} else {
												panic("uknown operator")
								}
								for _, r := range ranges {
												var pf, pt, pfc, ptc int
												if operator == "+" {
																pf, pt = r.from - v, r.to - v
												} else {
																pf, pt = v - r.to, v - r.from
												}

												if comparator == ">" {
																pfc = max(pf, cond + 1)
																ptc = pt
												} else if comparator == "<" {
																pfc = pf
																ptc = min(pt, cond - 1)
												} else {
																pfc, ptc = pf, pt
												}

												if pfc <= ptc {
																rs = append(rs, Range{pfc, ptc})
												}

												if comparator == ">" {
																pfc = r.from
																ptc = min(r.to, cond)
																if pfc <= ptc {
																				rs = append(rs, Range{pfc, ptc})
																}
												} else if comparator == "<" {
																pfc = max(r.from, cond)
																ptc = r.to
																if pfc <= ptc {
																				rs = append(rs, Range{pfc, ptc})
																}
												}
								}
								slices.SortFunc(rs, func(a, b Range) int {
												d := cmp.Compare(a.from, b.from)
												if d != 0 {
																return d
												}
												return cmp.Compare(a.to, b.to)
								})
								var merged []Range
								for _, nr := range rs {
												if len(merged) == 0 {
																merged = append(merged, Range{nr.from, nr.to})
												} else {
																last := merged[len(merged) - 1]
																if nr.from <= last.to + 1 {
																				merged[len(merged) - 1].to = max(last.to, nr.to)
																} else {
																				merged = append(merged, Range{nr.from, nr.to})
																}
												}
								}
								ranges = nil
								for _, r := range merged {
												ranges = append(ranges, r)
								}
				}

				var sum int
				for _, r := range ranges {
								sum += r.to - r.from + 1
				}
				return sum
}
