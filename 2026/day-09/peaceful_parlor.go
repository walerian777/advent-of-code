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
				file, err := os.Open("input")
				if err != nil {
								panic("fopen")
				}
				defer func() {
								if err := file.Close(); err != nil {
												panic("fclose")
								}
				}()

				var grid [][]byte
				scanner := bufio.NewScanner(file)
				for scanner.Scan() {
								row := scanner.Text()
								grid = append(grid, []byte(row))

				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				rows := len(grid)
				cols := len(grid[0])

				// Corners
				grid[0][0] = 'F'
				grid[0][cols - 1] = '7'
				grid[rows - 1][0] = 'L'
				grid[rows - 1][cols - 1] = 'J'

				left := func(x, y int) int {
								if y <= 0 {
												return -1
								}
								switch grid[x][y - 1] {
								case '#':
												return -1
								case '.':
												return 0
								case '|':
												return -1
								case '-':
												return 1
								case 'F':
												return 1
								case '7':
												return -1
								case 'L':
												return 1
								case 'J':
												return -1
								}
								panic("oops")
				}
				right := func(x, y int) int {
								if y >= cols - 1 {
												return -1
								}
								switch grid[x][y + 1] {
								case '#':
												return -1
								case '.':
												return 0
								case '|':
												return -1
								case '-':
												return 1
								case 'F':
												return -1
								case '7':
												return 1
								case 'L':
												return -1
								case 'J':
												return 1
								}
								panic("oops")
				}
				up := func(x, y int) int {
								if x <= 0 {
												return -1
								}
								switch grid[x - 1][y] {
								case '#':
												return -1
								case '.':
												return 0
								case '|':
												return 1
								case '-':
												return -1
								case 'F':
												return 1
								case '7':
												return 1
								case 'L':
												return -1
								case 'J':
												return -1
								}
								panic("oops")
				}
				down := func(x, y int) int {
								if x >= rows - 1 {
												return -1
								}
								switch grid[x + 1][y] {
								case '#':
												return -1
								case '.':
												return 0
								case '|':
												return 1
								case '-':
												return -1
								case 'F':
												return -1
								case '7':
												return -1
								case 'L':
												return 1
								case 'J':
												return 1
								}
								panic("oops")
				}

				delta := 1
				for delta > 0 {
								delta = 0
								for i := 0; i < rows; i++ {
												for j := 0; j < cols; j++ {
																if grid[i][j] != '.' {
																				continue
																}
																l, r, u, d := left(i, j), right(i, j), up(i, j), down(i, j)
																if l + r >= 0 && u + d == -2 || l + r == 2 && u + d <= 0 {
																				grid[i][j] = '-'
																				delta++
																} else if u + d >= 0 && l + r == -2 || u + d == 2 && l + r <= 0 {
																				grid[i][j] = '|'
																				delta++
																} else if l + d >= 0 && r + u == -2 || l + d == 2 && r + u <= 0 {
																				grid[i][j] = '7'
																				delta++
																} else if r + d >= 0 && l + u == -2 || r + d == 2 && l + u <= 0 {
																				grid[i][j] = 'F'
																				delta++
																} else if u + r >= 0 && l + d == -2 || u + r == 2 && l + d <= 0 {
																				grid[i][j] = 'L'
																				delta++
																} else if u + l >= 0 && r + d == -2 || u + l == 2 && r + d <= 0 {
																				grid[i][j] = 'J'
																				delta++
																}
												}
								}
				}

				score := func(x, y int) int {
								switch grid[x][y] {
								case '#':
												return 0
								case '.':
												return 0
								case '|':
												return 2
								case '-':
												return 3
								case 'F':
												return 5
								case '7':
												return 7
								case 'L':
												return 11
								case 'J':
												return 13
								}
								panic("oopsie")
				}

				var sum int
				for i := 0; i < rows; i++ {
								for j := 0; j < cols; j++ {
												s := score(i, j)
												if s == 0 {
																continue
												}
												sum += s * (1 + i + j * 1000)
								}
				}
				return sum
}

type Coord struct {
				x, y int
}
type State struct {
				grid [][]byte
				Coord
				visited map[Coord]struct{}
}
func part2() int {
				file, err := os.Open("input")
				if err != nil {
								panic("fopen")
				}
				defer func() {
								if err := file.Close(); err != nil {
												panic("fclose")
								}
				}()

				var grid [][]byte
				scanner := bufio.NewScanner(file)
				for scanner.Scan() {
								row := scanner.Text()
								grid = append(grid, []byte(row))

				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				rows := len(grid)
				cols := len(grid[0])

				// Corners
				grid[0][0] = 'F'
				grid[0][cols - 1] = '7'
				grid[rows - 1][0] = 'L'
				grid[rows - 1][cols - 1] = 'J'

				left := func(x, y int) int {
								if y <= 0 {
												return -1
								}
								switch grid[x][y - 1] {
								case '#':
												return -1
								case '.':
												return 0
								case '|':
												return -1
								case '-':
												return 1
								case 'F':
												return 1
								case '7':
												return -1
								case 'L':
												return 1
								case 'J':
												return -1
								}
								panic("oops")
				}
				right := func(x, y int) int {
								if y >= cols - 1 {
												return -1
								}
								switch grid[x][y + 1] {
								case '#':
												return -1
								case '.':
												return 0
								case '|':
												return -1
								case '-':
												return 1
								case 'F':
												return -1
								case '7':
												return 1
								case 'L':
												return -1
								case 'J':
												return 1
								}
								panic("oops")
				}
				up := func(x, y int) int {
								if x <= 0 {
												return -1
								}
								switch grid[x - 1][y] {
								case '#':
												return -1
								case '.':
												return 0
								case '|':
												return 1
								case '-':
												return -1
								case 'F':
												return 1
								case '7':
												return 1
								case 'L':
												return -1
								case 'J':
												return -1
								}
								panic("oops")
				}
				down := func(x, y int) int {
								if x >= rows - 1 {
												return -1
								}
								switch grid[x + 1][y] {
								case '#':
												return -1
								case '.':
												return 0
								case '|':
												return 1
								case '-':
												return -1
								case 'F':
												return -1
								case '7':
												return -1
								case 'L':
												return 1
								case 'J':
												return 1
								}
								panic("oops")
				}

				delta := 1
				for delta > 0 {
								delta = 0
								for i := 0; i < rows; i++ {
												for j := 0; j < cols; j++ {
																if grid[i][j] != '.' {
																				continue
																}
																l, r, u, d := left(i, j), right(i, j), up(i, j), down(i, j)
																if l + r >= 0 && u + d == -2 || l + r == 2 && u + d <= 0 {
																				grid[i][j] = '-'
																				delta++
																} else if u + d >= 0 && l + r == -2 || u + d == 2 && l + r <= 0 {
																				grid[i][j] = '|'
																				delta++
																} else if l + d >= 0 && r + u == -2 || l + d == 2 && r + u <= 0 {
																				grid[i][j] = '7'
																				delta++
																} else if r + d >= 0 && l + u == -2 || r + d == 2 && l + u <= 0 {
																				grid[i][j] = 'F'
																				delta++
																} else if u + r >= 0 && l + d == -2 || u + r == 2 && l + d <= 0 {
																				grid[i][j] = 'L'
																				delta++
																} else if u + l >= 0 && r + d == -2 || u + l == 2 && r + d <= 0 {
																				grid[i][j] = 'J'
																				delta++
																}
												}
								}
				}

				// Here we go
				state := State{cloneGrid(grid), Coord{0, 0}, make(map[Coord]struct{})}
				var stack []State
				stack = append(stack, state)
				for len(stack) > 0 {
								v := stack[len(stack) - 1]
								stack = stack[0:len(stack) - 1]
								if isSolved(v.grid) {
												vscore := func(x, y int) int {
																switch v.grid[x][y] {
																case '#':
																				return 0
																case '.':
																				return 0
																case '|':
																				return 2
																case '-':
																				return 3
																case 'F':
																				return 5
																case '7':
																				return 7
																case 'L':
																				return 11
																case 'J':
																				return 13
																}
																panic("oopsie")
												}

												var sum int
												for i := 0; i < rows; i++ {
																for j := 0; j < cols; j++ {
																				s := vscore(i, j)
																				if s == 0 {
																								continue
																				}
																				sum += s * (1 + i + j * 1000)
																}
												}
												return sum
								}
								var cs []byte
								if v.grid[v.x][v.y] == '#' {
												continue
								} else if v.grid[v.x][v.y] == '.' {
												cs = []byte{'|', '-', 'F', '7', 'L', 'J'}
								} else {
												cs = append(cs, grid[v.x][v.y])
								}
								for _, c := range cs {
												ng := cloneGrid(v.grid)
												ng[v.x][v.y] = c

												valid := true
												for _, dd := range dirs(c) {
																dir := Coord{v.x+dd.x, v.y+dd.y}
																if dir.x < 0 || dir.x > rows - 1 || dir.y < 0 || dir.y > cols - 1 {
																				valid = false
																				break
																}
																nc := ng[dir.x][dir.y]
																if nc == '#' {
																				valid = false
																				break
																}
																if nc != '.' {
																				o := reverse(dd)
																				os := dirs(ng[dir.x][dir.y])
																				found := false
																				for _, od := range os {
																								if od == o {
																												found = true
																								}
																				}
																				if !found {
																								valid = false
																								break
																				}
																}
												}
												if !valid {
																continue
												}
												for _, dd := range dirs(c) {
																dir := Coord{v.x+dd.x, v.y+dd.y}
																if _, ok := v.visited[dir]; ok {
																				continue
																}
																nv := cloneVisited(v.visited)
																nv[dir] = struct{}{}
																stack = append(stack, State{ng, dir, nv})
												}
								}
				}

				return 0
}

func cloneGrid(grid [][]byte) [][]byte {
    cpy := make([][]byte, len(grid))
    for i, row := range grid {
						cpy[i] = append([]byte{}, row...)
    }
    return cpy
}

func cloneVisited(vis map[Coord]struct{}) map[Coord]struct{} {
				cpy := make(map[Coord]struct{}, len(vis))
				for k, v := range vis {
								cpy[k] = v
				}
				return cpy
}

func isSolved(grid [][]byte) bool {
				for i := 0; i < len(grid); i++ {
								for j := 0; j < len(grid[i]); j++ {
												if grid[i][j] == '.' {
																return false
												}
								}
				}
				return true
}

func neighbors(x, y int, grid [][]byte) []Coord {
				var cs []Coord
				if y > 0 && grid[x][y - 1] == '.'  {
								cs = append(cs, Coord{x, y - 1})
				}
				if y < len(grid[0]) - 1 && grid[x][y + 1] == '.'  {
								cs = append(cs, Coord{x, y + 1})
				}
				if x > 0 && grid[x - 1][y] == '.' {
								cs = append(cs, Coord{x - 1, y})
				}
				if x < len(grid) - 1 && grid[x + 1][y] == '.' {
								cs = append(cs, Coord{x + 1, y})
				}
				return cs
}

func dirs(c byte) []Coord {
				switch c {
				case '#':
								return []Coord{}
				case '.':
								return []Coord{}
				case '|':
								return []Coord{{0 - 1, 0}, {0 + 1, 0}}
				case '-':
								return []Coord{{0, 0 - 1}, {0, 0 + 1}}
				case 'F':
								return []Coord{{0 + 1, 0}, {0, 0 + 1}}
				case '7':
								return []Coord{{0 + 1, 0}, {0, 0 - 1}}
				case 'L':
								return []Coord{{0 - 1, 0}, {0, 0 + 1}}
				case 'J':
								return []Coord{{0 - 1, 0}, {0, 0 - 1}}
				}
				panic("oopsie")
}

func reverse(c Coord) Coord {
				if c.x == -1 {
								return Coord{1, 0}
				}
				if c.x == 1 {
								return Coord{-1, 0}
				}
				if c.y == -1 {
								return Coord{0, 1}
				}
				if c.y == 1 {
								return Coord{0, -1}
				}
				panic("ops")
}
