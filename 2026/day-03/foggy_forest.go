package main

import (
				"bufio"
				"fmt"
				"os"
)

func main() {
				fmt.Println(part1());
				fmt.Println(part2());
}

func part1() int {
				f, err := os.Open("input");
				if err != nil {
								panic("fopen");
				}
				defer func() {
								err := f.Close();
								if err != nil {
												panic("fclose");
								}
				}()

				scanner := bufio.NewScanner(f);
				var grid [][]rune;
				for scanner.Scan() {
								l := scanner.Text();
								row := make([]rune, len(l), len(l));
								for i, c := range l {
												row[i] = c;
								}
								grid = append(grid, row);
				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				var cnt int;
				for i := 0; i < len(grid) - 1; i++ {
								for j := 0; j < len(grid[0]) - 1; j++ {
												if grid[i][j] == '.' {
																continue
												}
												for k := j + 1; k < len(grid[0]); k++ {
																if grid[i][k] == '.' {
																				continue
																}
																d := k - j;
																if i + d >= len(grid) {
																				continue
																}
																if grid[i+d][j] == '#' && grid[i+d][k] == '#' {
																				cnt++
																}

												}
								}
				}
				return cnt;
}

func part2() int {
				f, err := os.Open("input");
				if err != nil {
								panic("fopen");
				}
				defer func() {
								err := f.Close();
								if err != nil {
												panic("fclose");
								}
				}()

				scanner := bufio.NewScanner(f);
				var grid [][]rune;
				for scanner.Scan() {
								l := scanner.Text();
								row := make([]rune, len(l), len(l));
								for i, c := range l {
												row[i] = c;
								}
								grid = append(grid, row);
				}
				if err := scanner.Err(); err != nil {
								panic("scanner")
				}

				var cnt int;
				for i := 0; i < len(grid) - 1; i++ {
								for j := 0; j < len(grid[0]) - 1; j++ {
												if grid[i][j] == '.' {
																continue
												}
												for k := i; k < len(grid); k++ {
																for l := j + 1; l < len(grid[0]); l++ {
																				if grid[k][l] == '.' {
																								continue
																				}
																				dh := k - i;
																				dw := l - j;
																				if i + dw >= len(grid) || k + dw >= len(grid) {
																								continue
																				}
																				if j - dh < 0 || l - dh < 0 {
																								continue
																				}
																				if grid[i+dw][j-dh] == '#' && grid[k+dw][l-dh] == '#' {
																								cnt++
																				}
																}
												}
								}
				}
				return cnt;
}
