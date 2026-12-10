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
