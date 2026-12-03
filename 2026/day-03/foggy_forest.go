package main

import (
				"bufio"
				"fmt"
				"os"
)

func main() {
				fmt.Println(part1());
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
