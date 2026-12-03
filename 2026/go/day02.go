package main

import (
	"fmt"
	"log"
	"bytes"
)

var (
	waypoints = []byte("roygbv")
)

func distance(a, b byte) int {
	d := 0
	i := bytes.IndexByte(waypoints, a)
	j := bytes.IndexByte(waypoints, b)
	if i < 0 {
		panic(fmt.Errorf("Cannot find %c in %s", a, waypoints))
	}
	if j < 0 {
		panic(fmt.Errorf("Cannot find %c in %s", b, waypoints))
	}
	if i < j {
		d = j - i
	} else if i > j {
		d = len(waypoints) - (i - j)
	} else {
		d = len(waypoints)
	}
	// fmt.Printf("%c %c = %d\n", a, b, d)
	return d
}

func solve1(instructions []byte) int {
	curr := byte('r')
	d := 0
	for i := range instructions {
		b := instructions[i]
		if b < 'a' || b > 'z' {
			break
		}
		d += distance(curr, b)
		curr = b
	}
	return d
}

func solve2(instructions []byte) int {
	curr := byte('r')
	d := 0

	set := map[byte]int{}
	for i := range instructions {
		b := instructions[i]
		if b < 'a' || b > 'z' {
			continue
		}
		set[b]++
	}

	for len(set) > 0 {
		best_d := 0
		best_byte := byte(0)
		best_count := 0
		for b, count := range set {
			candidate_d := distance(curr, b)
			if candidate_d > best_d {
				best_d = candidate_d
				best_byte = b
				best_count = count
			}
		}

		d += best_d + len(waypoints) * (best_count - 1)
		delete(set, best_byte)
		curr = best_byte
		// fmt.Printf("%c %d %d %d\n", best_byte, best_d, best_count, d)
	}

	return d
}

func main() {
	instructions, err := GetDayInput(2026, 2)
	if err != nil {
		log.Fatal(err)
	}
	fmt.Printf("part 1: %d\n", solve1(instructions))
	fmt.Printf("part 2: %d\n", solve2(instructions))
}
