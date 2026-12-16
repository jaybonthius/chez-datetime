// Reads lines of a format name, a tab and a date, and writes for each the
// instant and offset Go reads, or "error".
package main

import (
	"bufio"
	"fmt"
	"net/http"
	"net/mail"
	"os"
	"strconv"
	"time"
)

func main() {
	in := bufio.NewScanner(os.Stdin)
	in.Buffer(make([]byte, 1<<20), 1<<20)
	out := bufio.NewWriter(os.Stdout)
	defer out.Flush()
	for in.Scan() {
		line := in.Text()
		tab := 0
		for line[tab] != '\t' {
			tab++
		}
		text, err := strconv.Unquote(line[tab+1:])
		if err != nil {
			panic(err)
		}
		var t time.Time
		switch line[:tab] {
		case "rfc3339":
			t, err = time.Parse(time.RFC3339, text)
		case "rfc5322":
			t, err = mail.ParseDate(text)
		case "http":
			t, err = http.ParseTime(text)
		default:
			panic(line)
		}
		if err != nil {
			fmt.Fprintln(out, "error")
		} else {
			_, offset := t.Zone()
			fmt.Fprintln(out, t.Unix(), t.Nanosecond(), offset)
		}
	}
}
