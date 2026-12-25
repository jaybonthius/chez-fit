// Command reference writes, as Scheme data, what github.com/muktihari/fit
// decodes from each file named on its command line.
package main

import (
	"bufio"
	"bytes"
	"fmt"
	"math"
	"os"
	"reflect"
	"strconv"
	"strings"

	"github.com/muktihari/fit/decoder"
	"github.com/muktihari/fit/profile/basetype"
	"github.com/muktihari/fit/proto"
)

var out = bufio.NewWriter(os.Stdout)

func str(s string) string {
	var b strings.Builder
	b.WriteByte('"')
	for _, r := range s {
		if r >= ' ' && r <= '~' && r != '"' && r != '\\' {
			b.WriteRune(r)
		} else {
			fmt.Fprintf(&b, "\\x%x;", r)
		}
	}
	b.WriteByte('"')
	return b.String()
}

func float(f float64) string {
	switch {
	case math.IsNaN(f):
		return "+nan.0"
	case math.IsInf(f, 1):
		return "+inf.0"
	case math.IsInf(f, -1):
		return "-inf.0"
	}
	return strconv.FormatFloat(f, 'g', -1, 64)
}

// element writes one number, or #f for its base type's invalid value. With
// scale or offset other than 1 and 0 it writes the scaled value.
func element(v reflect.Value, base basetype.BaseType, scale, offset float64) string {
	var n float64
	var s string
	invalid := false
	switch v.Kind() {
	case reflect.Int8, reflect.Int16, reflect.Int32, reflect.Int64:
		x := v.Int()
		invalid = x == map[reflect.Kind]int64{reflect.Int8: math.MaxInt8, reflect.Int16: math.MaxInt16,
			reflect.Int32: math.MaxInt32, reflect.Int64: math.MaxInt64}[v.Kind()]
		n, s = float64(x), strconv.FormatInt(x, 10)
	case reflect.Uint8, reflect.Uint16, reflect.Uint32, reflect.Uint64:
		x := v.Uint()
		bad := map[reflect.Kind]uint64{reflect.Uint8: math.MaxUint8, reflect.Uint16: math.MaxUint16,
			reflect.Uint32: math.MaxUint32, reflect.Uint64: math.MaxUint64}[v.Kind()]
		switch base {
		case basetype.Uint8z, basetype.Uint16z, basetype.Uint32z, basetype.Uint64z:
			bad = 0
		}
		invalid = x == bad
		n, s = float64(x), strconv.FormatUint(x, 10)
	case reflect.Float32:
		invalid = math.Float32bits(float32(v.Float())) == math.MaxUint32
		n, s = v.Float(), float(v.Float())
	case reflect.Float64:
		invalid = math.Float64bits(v.Float()) == math.MaxUint64
		n, s = v.Float(), float(v.Float())
	default:
		panic("unexpected kind " + v.Kind().String())
	}
	if invalid {
		return "#f"
	}
	if scale != 1 || offset != 0 {
		return float(n/scale - offset)
	}
	return s
}

func value(v proto.Value, base basetype.BaseType, scale, offset float64) string {
	x := v.Any()
	if x == nil {
		return "#f"
	}
	switch s := x.(type) {
	case string:
		if s == "" {
			return "#f"
		}
		return str(s)
	case []string:
		switch len(s) {
		case 0:
			return "#f"
		case 1:
			return str(s[0])
		}
		parts := make([]string, len(s))
		for i := range s {
			parts[i] = str(s[i])
		}
		return "#(" + strings.Join(parts, " ") + ")"
	}
	r := reflect.ValueOf(x)
	if r.Kind() != reflect.Slice {
		return element(r, base, scale, offset)
	}
	if base == basetype.Byte && r.Type().Elem().Kind() == reflect.Uint8 {
		b := r.Bytes()
		all := true
		parts := make([]string, len(b))
		for i := range b {
			all = all && b[i] == 0xff
			parts[i] = strconv.Itoa(int(b[i]))
		}
		if all {
			return "#f"
		}
		return "#vu8(" + strings.Join(parts, " ") + ")"
	}
	parts := make([]string, r.Len())
	some := false
	for i := range parts {
		parts[i] = element(r.Index(i), base, scale, offset)
		some = some || parts[i] != "#f"
	}
	if !some {
		return "#f"
	}
	return "#(" + strings.Join(parts, " ") + ")"
}

func dump(mesg *proto.Message) {
	fmt.Fprintf(out, "(%d (", mesg.Num)
	for i := range mesg.Fields {
		f := &mesg.Fields[i]
		name, scale, offset := f.Name, f.Scale, f.Offset
		if sub := f.SubFieldSubtitution(mesg); sub != nil {
			name, scale, offset = sub.Name, sub.Scale, sub.Offset
		}
		id := str(strings.ReplaceAll(name, "_", "-"))
		if name == "unknown" {
			id = strconv.Itoa(int(f.Num))
		}
		fmt.Fprintf(out, "#(%d %s %s %s %v)", f.Num, id, value(f.Value, f.BaseType, 1, 0),
			value(f.Value, f.BaseType, scale, offset), map[bool]string{true: "#t", false: "#f"}[f.IsExpandedField])
	}
	fmt.Fprint(out, ") (")
	for i := range mesg.DeveloperFields {
		f := &mesg.DeveloperFields[i]
		fmt.Fprintf(out, "#(%d %d %s)", f.DeveloperDataIndex, f.Num, value(f.Value, 0xff, 1, 0))
	}
	fmt.Fprint(out, "))\n")
}

type listener struct{}

func (listener) OnMesg(m proto.Message) { dump(&m) }

func main() {
	defer out.Flush()
	for _, name := range os.Args[1:] {
		data, err := os.ReadFile(name)
		if err != nil {
			fmt.Fprintln(os.Stderr, err)
			os.Exit(1)
		}
		fmt.Fprintf(out, "(file %s)\n", str(name))
		// Its file CRC leaves the header out, which is wrong for a header
		// that carries no CRC of its own.
		dec := decoder.New(bytes.NewReader(data), decoder.WithIgnoreChecksum(),
			decoder.WithBroadcastOnly(), decoder.WithMesgListener(listener{}))
		for dec.Next() {
			if _, err := dec.Decode(); err != nil {
				fmt.Fprintf(out, "(failed %s)\n", str(err.Error()))
				break
			}
		}
		out.Flush()
	}
}
