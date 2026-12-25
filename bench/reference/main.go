// Command reference times github.com/muktihari/fit on the files named on its
// command line.
package main

import (
	"bytes"
	"fmt"
	"os"
	"sort"
	"time"

	"github.com/muktihari/fit/decoder"
)

func main() {
	var inputs [][]byte
	total := 0
	for _, name := range os.Args[1:] {
		data, err := os.ReadFile(name)
		if err != nil {
			panic(err)
		}
		inputs = append(inputs, data)
		total += len(data)
	}
	var times []float64
	for k := 0; k < 5; k++ {
		start := time.Now()
		for _, data := range inputs {
			// Its CRC check fails on a header that has none, so it is off.
			dec := decoder.New(bytes.NewReader(data), decoder.WithIgnoreChecksum())
			for dec.Next() {
				if _, err := dec.Decode(); err != nil {
					panic(err)
				}
			}
		}
		times = append(times, time.Since(start).Seconds())
	}
	sort.Float64s(times)
	fmt.Printf("muktihari/fit, every message kept, no CRC: %.3f s, %.1f MB/s\n",
		times[2], float64(total)/times[2]/1e6)
}
