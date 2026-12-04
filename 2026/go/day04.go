package main

import (
	"fmt"
	"log"
	"bytes"
)

func match1(pat, s []byte) []byte {
	p := make([]byte, len(pat))
	copy(p, pat)
	for i := range pat {
		if i >= len(s) {
			break
		}
		if pat[i] == s[i] {
			p[i] = pat[i]
		} else if pat[i] == '?' {
			p[i] = s[i]
		} else if s[i] == '?' {
			p[i] = pat[i]
		} else {
			return nil
		}
	}
	return p
}

func matchAll(pat, s []byte) []byte {
	for len(s) > 0 && pat != nil {
		pat = match1(pat, s)
		s = s[min(len(s),len(pat)):]
	}
	return pat
}

func findMatches(s []byte) int {
	m := []byte{}
	count := len(s)
	for i := 1; i < len(s); i++ {
		pat := s[:i]
		if m = matchAll(pat, s); m != nil {
			count = len(m)
			break
		}
	}
	return count
}

func main() {
	raw, err := GetDayInput(2026, 4)
	if err != nil {
		log.Fatal(err)
	}

	rows := bytes.Split(raw, []byte{'\n'})

	// rows = [][]byte{
	//	[]byte("rgbrgbrgbr"),
	//	[]byte("?rv"),
	//	[]byte("o??v???y"),
	//	[]byte("??bg?v??"),
	//	[]byte("??b?????"),
	//	[]byte("???"),
	//	[]byte{},
	// }

	total := 0
	for i := range rows[:len(rows)-1] {
		total += findMatches(rows[i])
	}

	fmt.Printf("Part 1: %d\n", total)

	fmt.Printf("Part 2: %d\n", findMatches(bytes.Join(rows, nil)))
}
