package main

import (
				"bufio"
				"fmt"
				"os"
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
				res := 1
				var grid [][]byte
				for scanner.Scan() {
								l := scanner.Text()
								if l == "" {
												res *= score(grid)
												grid = [][]byte{}
												continue
								}
								grid = append(grid, []byte(l))
				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}
				res *= score(grid)
				return res
}

type Coord struct {
				x, y int
}

func score(grid [][]byte) int {
				var steps int
				for i := range grid {
								for j := range grid[i] {
												if grid[i][j] == '@' {
																steps += subscore(grid, Coord{i, j})
												}
								}
				}
				return steps
}

func subscore(grid [][]byte, source Coord) int {
				var steps int
				dist := make(map[Coord]int)
				prev := make(map[Coord]Coord)
				q := make(map[Coord]struct{})

				for i := range grid {
								for j := range grid[i] {
												if grid[i][j] == '#' {
																continue
												}
												c := Coord{i, j}
												dist[c] = 999999999
												q[c] = struct{}{}
								}
				}
				dist[source] = 0
				for len(q) > 0 {
								min := -1
								var u Coord
								for k := range q {
												v := dist[k]
												if min == -1 || v < min {
																min = v
																u = k
												}
								}
								delete(q, u)
								// fmt.Println(len(q), u, string(grid[u.x][u.y]))
								if grid[u.x][u.y] == 'S' {
												var path int
												for {
																path++
																if nu, ok := prev[u]; ok {
																				u = nu
																} else {
																				break
																}
												}
												steps += (path - 1)
												break
								}

								for _, v := range edges(u, len(grid), len(grid[0])) {
												if grid[v.x][v.y] == '#' {
																continue
												}
												alt := dist[u] + 1
												if alt < dist[v] {
																dist[v] = alt
																prev[v] = u
												}
								}
				}
				return steps
}

func edges(c Coord, rows, cols int) []Coord {
				var cs []Coord
				if c.x > 0 {
								cs = append(cs, Coord{c.x - 1, c.y})
				}
				if c.x < rows - 1 {
								cs = append(cs, Coord{c.x + 1, c.y})
				}
				if c.y > 0 {
								cs = append(cs, Coord{c.x, c.y - 1})
				}
				if c.y < cols - 1 {
								cs = append(cs, Coord{c.x, c.y + 1})
				}
				return cs
}
