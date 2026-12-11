package main

import (
				"bufio"
				"fmt"
				"os"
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
				res := 1
				var grid [][]byte
				for scanner.Scan() {
								l := scanner.Text()
								if l == "" {
												res *= parallelScore(grid)
												grid = [][]byte{}
												continue
								}
								grid = append(grid, []byte(l))
				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}
				res *= parallelScore(grid)
				return res
}

type Position struct {
				key string
				g   int
}

func parallelScore(grid [][]byte) int {
				cols := len(grid[0])
				var start []byte
				for i := range grid {
								for j := range grid[i] {
												if grid[i][j] == '@' {
																k := i*cols + j
																start = append(start, byte(k>>8), byte(k))
												}
								}
				}
				near := gridDist(grid)
				h := func(key string) int {
								m := 0
								for i := 0; i < len(key); i += 2 {
												if d := near[int(key[i])<<8|int(key[i+1])]; d > m {
																m = d
												}
								}
								return m
				}
				state := string(start)
				gScore := map[string]int{state: 0}
				buckets := make([][]Position, h(state)+1)
				buckets[h(state)] = []Position{{state, 0}}
				for f := 0; f < len(buckets); f++ {
								for len(buckets[f]) > 0 {
												current := buckets[f][len(buckets[f])-1]
												buckets[f] = buckets[f][:len(buckets[f])-1]
												if current.g > gScore[current.key] {
																continue
												}
												if h(current.key) == 0 {
																return current.g
												}
												for _, neighbor := range neighbors(current.key, grid) {
																tentativeG := current.g + 1
																if old, ok := gScore[neighbor]; !ok || tentativeG < old {
																				gScore[neighbor] = tentativeG
																				nf := tentativeG + h(neighbor)
																				for len(buckets) <= nf {
																								buckets = append(buckets, nil)
																				}
																				buckets[nf] = append(buckets[nf], Position{neighbor, tentativeG})
																}
												}
								}
				}
				panic("oops")
}

func neighbors(key string, grid [][]byte) []string {
				cols := len(grid[0])
				var nbs []string
				for _, d := range []int{cols, -cols, 1, -1} {
								nb := []byte(key)
								for i := 0; i < len(nb); i += 2 {
												n := (int(nb[i])<<8 | int(nb[i+1])) + d
												if grid[n/cols][n%cols] != '#' {
																nb[i], nb[i+1] = byte(n>>8), byte(n)
												}
								}
								nbs = append(nbs, string(nb))
				}
				return nbs
}

func gridDist(grid [][]byte) map[int]int {
				cols := len(grid[0])
				dist := make(map[int]int)
				var q []int
				for i := range grid {
								for j := range grid[i] {
												if grid[i][j] == 'S' {
																dist[i*cols+j] = 0
																q = append(q, i*cols+j)
												}
								}
				}
				for len(q) > 0 {
								u := q[0]
								q = q[1:]
								for _, d := range []int{cols, -cols, 1, -1} {
												v := u + d
												if _, ok := dist[v]; ok || grid[v/cols][v%cols] == '#' {
																continue
												}
												dist[v] = dist[u] + 1
												q = append(q, v)
								}
				}
				return dist
}
