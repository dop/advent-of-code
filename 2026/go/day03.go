package main

import (
	"fmt"
	"log"
	"bytes"
)

type Forest [][]byte

func parseForest(raw []byte) Forest {
	rows := bytes.Split(raw, []byte{'\n'})
	return rows[:len(rows)-1]
}

func countSquares(forest Forest) int {
	var count int
	R := len(forest)
	C := len(forest[0])
	for r := 0; r < R; r++ {
		for c := 0; c < C - 1; c++ {
			for cc := c + 1; cc < C; cc++ {
				if forest[r][c] == '#' && forest[r][cc] == '#' {
					d := cc - c
					if r + d < R && forest[r+d][c] == '#' && forest[r+d][cc] == '#' {
						count++
					}
				}
			}
		}
	}
	return count
}

func countRotatedSquares(forest Forest) int {
	var count int
	R := len(forest)
	C := len(forest[0])

	isValid := func (r, c int) bool {
		return r >= 0 && c >= 0 && r < R && c < C
	}

	isTree := func (r, c int) bool {
		return isValid(r, c) && forest[r][c] == '#'
	}

	for r := 0; r < R; r++ {
		for c := 0; c < C - 1; c++ {
			for rr := r; rr < R; rr++ {
				for cc := c + 1; cc < C; cc++ {
					if isTree(r, c) && isTree(rr, cc) {
						dr := rr - r
						dc := cc - c
						r1 := rr + dc
						c1 := cc - dr
						r2 := r + dc
						c2 := c - dr
						if isTree(r1, c1) && isTree(r2, c2) {
							count++
						}
					}
				}
			}
		}
	}
	return count
}

func main() {
	raw, err := GetDayInput(2026, 3)
	if err != nil {
		log.Fatal(err)
	}

	f := parseForest(raw)

	var count int

	count = countSquares(f)
	fmt.Printf("Part 1: %d\n", count)

	count = countRotatedSquares(f)
	fmt.Printf("Part 2: %d\n", count)
}
