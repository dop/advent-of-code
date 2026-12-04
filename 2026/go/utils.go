package main

import (
	_ "embed"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"net/http"
	"os"
	"strings"
)

//go:embed .session
var session string

func FetchDayInput(year, day int) ([]byte, error) {
	url := fmt.Sprintf("https://adventofcode.com/%d/day/%d/input", year, day)
	req, err := http.NewRequest("GET", url, nil)

	fmt.Printf("Fetching %s\n", url)

	if err != nil {
		return nil, fmt.Errorf("could not create request to fetch year %d day %d input: %v", year, day, err)
	}

	req.AddCookie(&http.Cookie{
		Name: "session",
		Value: strings.TrimSpace(session),
	})

	client := http.Client{}
	res, err := client.Do(req)
	if err != nil {
		return nil, fmt.Errorf("could not request %v: %v", *req, err)
	}
	defer res.Body.Close()

	input, err := io.ReadAll(res.Body)
	if err != nil {
		return nil, fmt.Errorf("could not read body of %v: %v", *res, err)
	}

	return input, nil
}

func GetDayInput(year, day int) ([]byte, error) {
	path := fmt.Sprintf("inputs/%d_%d.txt", year, day)
	f, err := os.Open(path)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			if err := os.MkdirAll("inputs", 0770); err != nil {
				return nil, fmt.Errorf("cannot create inputs dir: %v", err)
			}
			input, err := FetchDayInput(year, day)
			if err != nil {
				return nil, fmt.Errorf("unable to fetch input for year %d day %d: %v", year, day, err)
			}
			err = os.WriteFile(path, input, 0660)
			if err != nil {
				fmt.Printf("failed to cache input in %s", path)
			}
			return input, nil
		} else {
			return nil, fmt.Errorf("can't access %s: %v", path, err)
		}
	} else {
		fmt.Printf("Reading %s\n", path)
	}

	input, err := io.ReadAll(f)
	if err != nil {
		return nil, fmt.Errorf("failed to read %s: %v", path, err)
	}
	defer f.Close()

	return input, nil
}
