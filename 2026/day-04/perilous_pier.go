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
				f, err := os.Open("input")
				if err != nil {
								panic("fopen");
				}
				defer func() {
								err := f.Close();
								if err != nil {
												panic("fclose");
								}
				}()

				var sum int
				scanner := bufio.NewScanner(f);
				scan:
								for scanner.Scan() {
												l := scanner.Text();
								outer:
												for i := 1; i < len(l); i++ {

																for k := 0; k < i; k++ {
																				c := byte('$')
																				for j := k; j < len(l); j += i {
																								if l[j] == '?' {
																												continue
																								}
																								if c == '$' {
																												c = l[j]
																												continue
																								}
																								if c == l[j] {
																												continue
																								}
																								continue outer;
																				}
																}

																sum += i
																continue scan;
												}

												sum += len(l)
								}

				if err := scanner.Err(); err != nil {
								panic("scan")
				}

				return sum;
}

func part2() int {
				f, err := os.Open("input")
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
				var l string

				for scanner.Scan() {
								t := scanner.Text();
								l += t
				}

				if err := scanner.Err(); err != nil {
								panic("scan")
				}

								outer:
												for i := 1; i < len(l); i++ {

																for k := 0; k < i; k++ {
																				c := byte('$')
																				for j := k; j < len(l); j += i {
																								if l[j] == '?' {
																												continue
																								}
																								if c == '$' {
																												c = l[j]
																												continue
																								}
																								if c == l[j] {
																												continue
																								}
																								continue outer;
																				}
																}

																return i
												}
				return 0;
}
