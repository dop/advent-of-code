package main

import (
	"bytes"
	"cmp"
	_ "embed"
	"fmt"
	"io"
	"log"
	"slices"
)

type Entry struct {
	Id, Count int
}

func main() {
	input, err := GetDayInput(2026, 1)
	if err != nil {
		log.Fatal(err)
	}
	r := bytes.NewReader(input)
	id := 0
	counts := map[int]int{}
	for {
		_, err := fmt.Fscan(r, &id)
		if err == io.EOF {
			break
		}
		if err != nil {
			log.Fatal(err)
		}
		counts[id]++
	}

	countList := []Entry{}
	for id, count := range counts {
		countList = append(countList, Entry{id, count})
	}

	slices.SortFunc(countList, func (a, b Entry) int {
		return cmp.Compare(a.Count, b.Count)
	})

	small := countList[0:3]
	large := countList[len(countList)-3:]

	part1 := 1
	for i := range large {
		part1 = part1 * large[i].Id
	}

	part2 := 1
	for i := range small {
		part2 = part2 * small[i].Id
	}

	fmt.Printf("part 1: %d\n", part1)
	fmt.Printf("part 2: %d\n", part2)
}
