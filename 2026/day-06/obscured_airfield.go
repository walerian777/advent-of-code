package main

import (
				"bufio"
				"fmt"
				"os"
				"strings"
)
func main() {
				fmt.Println(part1())
				fmt.Println(part2())
}

type Light struct {
				id string
				ls map[*Light]struct{}
}

func NewLight(id string) *Light {
				ls := make(map[*Light]struct{})
				return &Light{id, ls}
}

func part1() string {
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

				grid := make(map[string]*Light)

				for scanner.Scan() {
								l := scanner.Text()
								id, rest, ok := strings.Cut(l, "-")
								if !ok {
												panic("- not found")
								}
								conns := strings.Split(rest, ",")

								if _, ok := grid[id]; !ok {
												grid[id] = NewLight(id)
								}
								light := grid[id]
								for _, conn := range conns {
												if _, ok := grid[conn]; !ok {
																grid[conn] = NewLight(conn)
												}
												connLight := grid[conn]
												if _, ok := light.ls[connLight]; !ok {
																light.ls[connLight] = struct{}{}
																connLight.ls[light] = struct{}{}
												}

								}
				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				goal := ""
				min := 99999999
				for id := range grid {
								max := dijkstra(grid, id)
								if max < min {
												min = max
												goal = id
								}
				}

				return goal;
}

func dijkstra(grid map[string]*Light, source string) int {
				q := make(map[string]struct{})
				prev := make(map[string]string)
				dist := make(map[string]int)
				for id := range grid {
								dist[id] = 99999999999
								prev[id] = "UNDEF"
								q[id] = struct{}{}
				}
				dist[source] = 0
				for len(q) > 0 {
								min := 99999999999
								u := ""
								for k := range q {
												v := dist[k]
												if v < min {
																u = k
																min = v
												}
								}
								delete(q, u)

								for v := range grid[u].ls {
												alt := dist[u] + 1
												if alt < dist[v.id] {
																dist[v.id] = alt
																prev[v.id] = u
												}
								}
				}
				max := 0
				for _, d := range dist {
								if d > max {
												max = d
								}
				}
				return max
}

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

				grid := make(map[string]*Light)

				for scanner.Scan() {
								l := scanner.Text()
								id, rest, ok := strings.Cut(l, "-")
								if !ok {
												panic("- not found")
								}
								conns := strings.Split(rest, ",")

								if _, ok := grid[id]; !ok {
												grid[id] = NewLight(id)
								}
								light := grid[id]
								for _, conn := range conns {
												if _, ok := grid[conn]; !ok {
																grid[conn] = NewLight(conn)
												}
												connLight := grid[conn]
												if _, ok := light.ls[connLight]; !ok {
																light.ls[connLight] = struct{}{}
																connLight.ls[light] = struct{}{}
												}

								}
				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}


				r1 :=  dijkstraTarget(grid, "2026", "1")
				r2 :=  dijkstraTarget(grid, "2026", "2")
				r3 :=  dijkstraTarget(grid, "2026", "3")
				x1, y1 := 47, 30
				x2, y2 := 29, 59
				x3, y3 := 56, 35

				a := 2 * (x2 - x1)
				b := 2 * (y2 - y1)
				c := r1*r1 - r2*r2 + x2*x2 - x1*x1 + y2*y2 - y1*y1

				d := 2 * (x3 - x1)
				e := 2 * (y3 - y1)
				f := r1*r1 - r3*r3 + x3*x3 - x1*x1 + y3*y3 - y1*y1

				determinant := a*e - b*d
				x := (c*e - b*f) / determinant
				y := (a*f - c*d) / determinant

				return fmt.Sprintf("%d,%d\n", x, y)

}


func dijkstraTarget(grid map[string]*Light, source, target string) int {
				q := make(map[string]struct{})
				prev := make(map[string]string)
				dist := make(map[string]int)
				for id := range grid {
								dist[id] = 99999999999
								prev[id] = "UNDEF"
								q[id] = struct{}{}
				}
				dist[source] = 0
				for len(q) > 0 {
								min := 99999999999
								u := ""
								for k := range q {
												v := dist[k]
												if v < min {
																u = k
																min = v
												}
								}
								delete(q, u)
								if u == target {
												return dist[u];
								}
								for v := range grid[u].ls {
												alt := dist[u] + 1
												if alt < dist[v.id] {
																dist[v.id] = alt
																prev[v.id] = u
												}
								}
				}
				return dist[target]
}
