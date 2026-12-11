package main

import (
				"bufio"
				"fmt"
				"os"
				"strconv"
				"strings"
)

func main() {
				fmt.Println(part1())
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
