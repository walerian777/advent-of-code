package main

import (
				"fmt"
				"os"
				"bufio"
				"sort"
				"strconv"
				"strings"
)

func main() {
				fmt.Println(part1())
				fmt.Println(part2())
}

type Ins struct {
				target string
				source1 string
				source2 string
				op string
				coord1 int
				coord2 int
}

func NewBetween(t, s1, s2 string) Ins {
				return Ins{t, s1, s2, "bw", 0, 0}
}

func NewAt(t string, c1, c2 int) Ins {
				return Ins{t, "", "", "at", c1, c2}
}

func NewFrom(t, s1 string, c1, c2 int) Ins {
				return Ins{t, s1, "", "fr", c1, c2}
}

func part1() string {
				file, err := os.Open("input")
				if err != nil {
								panic("fopen")
				}
				defer func() {
								if err := file.Close(); err != nil {
												panic("fclose")
								}
				}()

				scanner := bufio.NewScanner(file)
				all := make(map[string]Ins)
				for scanner.Scan() {
								l := scanner.Text()
								parts := strings.Split(l, " ")
								var ins Ins
								if strings.Contains(l, " between ") {
												ins = NewBetween(parts[0], parts[3], parts[5])
								} else if strings.Contains(l, " is at ") {
												coords := strings.SplitN(parts[3], ",", 2)
												v1, err := strconv.Atoi(coords[0])
												if err != nil {
																panic(err)
												}
												v2, err := strconv.Atoi(coords[1])
												if err != nil {
																panic(err)
												}
												ins = NewAt(parts[0], v1, v2)
								} else if strings.Contains(l, " from ") {
												coords := strings.SplitN(parts[2], ",", 2)
												v1, err := strconv.Atoi(coords[0])
												if err != nil {
																panic(err)
												}
												v2, err := strconv.Atoi(coords[1])
												if err != nil {
																panic(err)
												}
												ins = NewFrom(parts[0], parts[4], v1, v2)
								} else {
												panic("no match")
								}
								all[parts[0]] = ins

				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}
				coords := make(map[string][2]int)
				unknown := []string{"SHOVEL"}
				for len(unknown) > 0 {
								lst := unknown[len(unknown) - 1]
								curr := all[lst]
								if curr.op == "bw" {
												c1, ok1 := coords[curr.source1]
												c2, ok2 := coords[curr.source2]
												if ok1 && ok2 {
																x := (c1[0] + c2[0]) / 2
																y := (c1[1] + c2[1]) / 2
																coords[curr.target] = [2]int{x, y}
																unknown = unknown[0:len(unknown) - 1]
												}
												if !ok1 {
																unknown = append(unknown, curr.source1)
												}
												if !ok2 {
																unknown = append(unknown, curr.source2)
												}
								} else if curr.op == "at" {
												coords[curr.target] = [2]int{curr.coord1, curr.coord2}
												unknown = unknown[0:len(unknown) - 1]
								} else if curr.op == "fr" {
												c, ok := coords[curr.source1]
												if !ok {
																unknown = append(unknown, curr.source1)
												} else {
																coords[curr.target] = [2]int{c[0]+curr.coord1, c[1]+curr.coord2}
																unknown = unknown[0:len(unknown) - 1]
												}
								} else {
												panic("oops")
								}
				}
				c := coords["SHOVEL"]
				return fmt.Sprintf("%d,%d", c[0], c[1])
}

const eps = 1e-10

func part2() string {
				file, err := os.Open("input")
				if err != nil {
								panic("fopen")
				}
				defer func() {
								if err := file.Close(); err != nil {
												panic("fclose")
								}
				}()

				scanner := bufio.NewScanner(file)
				all := make(map[string]Ins)
				for scanner.Scan() {
								l := scanner.Text()
								parts := strings.Split(l, " ")
								var ins Ins
								if strings.Contains(l, " between ") {
												ins = NewBetween(parts[0], parts[3], parts[5])
								} else if strings.Contains(l, " is at ") {
												coords := strings.SplitN(parts[3], ",", 2)
												v1, err := strconv.Atoi(coords[0])
												if err != nil {
																panic(err)
												}
												v2, err := strconv.Atoi(coords[1])
												if err != nil {
																panic(err)
												}
												ins = NewAt(parts[0], v1, v2)
								} else if strings.Contains(l, " from ") {
												coords := strings.SplitN(parts[2], ",", 2)
												v1, err := strconv.Atoi(coords[0])
												if err != nil {
																panic(err)
												}
												v2, err := strconv.Atoi(coords[1])
												if err != nil {
																panic(err)
												}
												ins = NewFrom(parts[0], parts[4], v1, v2)
								} else {
												panic("no match")
								}
								all[parts[0]] = ins

				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				nodes := make([]string, 0, len(all))
				for node := range all {
								nodes = append(nodes, node)
				}
				sort.Strings(nodes)
				index := make(map[string]int, len(nodes))
				for i, node := range nodes {
								index[node] = i
				}

				var matrix [][]complex128
				for _, curr := range all {
								row := make([]complex128, len(nodes) + 1)
								if curr.op == "bw" {
												row[index[curr.target]] = 2
												row[index[curr.source1]] = -1
												row[index[curr.source2]] = -1
												matrix = append(matrix, row)
								} else if curr.op == "at" {
												row[index[curr.target]] = 1
												row[len(nodes)] = complex(float64(curr.coord1), float64(curr.coord2))
                        matrix = append(matrix, row)
								} else if curr.op == "fr" {
												row[index[curr.target]] = 1
												row[index[curr.source1]] = -1
												row[len(nodes)] =  complex(float64(curr.coord1), float64(curr.coord2))
												matrix = append(matrix, row)
								} else {
												panic("oops")
								}
				}

				m, n := len(matrix), len(matrix[0])
				row := 0
				for col := range n - 1 {
								pivot := -1
								for i := row; i < m; i++ {
												if abs(matrix[i][col]) > eps {
																pivot = i
																break
												}
								}
								if pivot == -1 {
												continue
								}
								matrix[row], matrix[pivot] = matrix[pivot], matrix[row]
								divisor := matrix[row][col]
								for j := 0; j < n; j++ {
												matrix[row][j] /= divisor
								}
								for i := 0; i < m; i++ {
												if i == row || abs(matrix[i][col]) <= eps {
																continue
												}
												factor := matrix[i][col]
												for j := 0; j < n; j++ {
																matrix[i][j] -= factor * matrix[row][j]
												}
								}
								row++
				}

				target := index["X"]
				for _, line := range matrix {
								if abs(line[target]-1) >= eps {
												continue
								}

								isSolved := true
								for i := 0; i < len(nodes); i++ {
												if i != target && abs(line[i]) >= eps {
																isSolved = false
																break
												}
								}
								if isSolved {
												return fmt.Sprintf("%g,%g", real(line[len(all)]), imag(line[len(all)]))

								}
				}

				return ".,."
}

func abs(z complex128) float64 {
	return realAbs(real(z))*realAbs(real(z)) + realAbs(imag(z))*realAbs(imag(z))
}

func realAbs(x float64) float64 {
	if x < 0 {
		return -x
	}
	return x
}
