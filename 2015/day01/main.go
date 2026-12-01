package main

import (
	"bufio"
	"fmt"
	"io"
	"log"
	"os"
)

func main() {
	filepath := os.Args[1]
	file, err := os.Open(filepath)
	if err != nil {
		log.Fatalf("%v\n", err)
	}
	defer file.Close()

	floor := 0
	pos := 0
	score2 := 0

	reader := bufio.NewReader(file)

	for {
		pos += 1
		char, _, err := reader.ReadRune()
		if err == io.EOF {
			break
		}
		if err != nil {
			log.Fatalf("Error reading file : %v", err)
		}
		switch char {
		case ')':
			floor -= 1
		case '(':
			floor += 1
		default:
			log.Fatalf("Unknown char : %v", char)
		}
		if score2 == 0 && floor == -1 {
			score2 = pos
		}
	}
	score1 := floor

	fmt.Printf("score 1 : %d\n", score1)
	fmt.Printf("score 2 : %d\n", score2)
}
