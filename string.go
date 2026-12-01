// Copyright (c) 2022, Peter Ohler, All rights reserved.

package slip

import (
	"unicode/utf8"
)

// StringSymbol is the symbol with a value of "string".
const StringSymbol = Symbol("string")

// String is a string Object.
type String string

// String representation of the Object.
func (obj String) String() string {
	return string(obj.Append([]byte{}))
}

// Append a buffer with a representation of the Object.
func (obj String) Append(b []byte) []byte {
	return printer.Append(b, obj, 0)
}

// Readably appends the object to a byte slice. If p.Readbly is true the
// objects is appended in a readable format otherwise a simple append which
// may or may not be readable.
func (obj String) Readably(b []byte, p *Printer) []byte {
	if p.Readably {
		b = appendReadableString(b, string(obj))
	} else {
		b = append(b, '"')
		b = append(b, obj...)
		b = append(b, '"')
	}
	return b
}

// Simplify the Object into a string.
func (obj String) Simplify() any {
	return string(obj)
}

// Equal returns true if this Object and the other are equal in value.
func (obj String) Equal(other Object) bool {
	return obj == other
}

// Hierarchy returns the class hierarchy as symbols for the instance.
func (obj String) Hierarchy() []Symbol {
	return []Symbol{StringSymbol, VectorSymbol, ArraySymbol, SequenceSymbol, TrueSymbol}
}

// SequenceType returns 'vector.
func (obj String) SequenceType() Symbol {
	return StringSymbol
}

// Length returns the length of the object.
func (obj String) Length() int {
	return len([]rune(obj))
}

// Eval returns self.
func (obj String) Eval(s *Scope, depth int) Object {
	return obj
}

// LoadForm returns a form that can be evaluated to create the object.
func (obj String) LoadForm() Object {
	return obj
}

const (
	//   0123456789abcdef0123456789abcdef
	readMap = "" +
		`........bto.fr..................` + // 0x00
		`oo"ooooooooooooooooooooooooooooo` + // 0x20
		`oooooooooooooooooooooooooooo\ooo` + // 0x40
		"ooooooooooooooooooooooooooooooo." + // 0x60
		`88888888888888888888888888888888` + // 0x80
		`88888888888888888888888888888888` + // 0xa0
		`88888888888888888888888888888888` + // 0xc0
		`88888888888888888888888888888888` //  0xe0
)

func appendReadableString(buf []byte, s string) []byte {
	buf = append(buf, '"')
	start := 0
	skip := 0
	for i, b := range []byte(s) {
		if i < skip {
			continue
		}
		c := readMap[b]
		switch c {
		case 'o':
			continue
		case '.':
			if start < i {
				buf = append(buf, s[start:i]...)
			}
			buf = append(buf, `\u00`...)
			buf = append(buf, hexChars[(b>>4)&0x0f])
			buf = append(buf, hexChars[b&0x0f])
			start = i + 1
		case '8':
			r, cnt := utf8.DecodeRuneInString(s[i:])
			switch r {
			case '\u2028':
				if start < i {
					buf = append(buf, s[start:i]...)
				}
				buf = append(buf, `\u2028`...)
				start = i + cnt
				skip = start
			case '\u2029':
				if start < i {
					buf = append(buf, s[start:i]...)
				}
				buf = append(buf, `\u2029`...)
				start = i + cnt
				skip = start
			case utf8.RuneError:
				if start < i {
					buf = append(buf, s[start:i]...)
				}
				buf = append(buf, `\ufffd`...)
				start = i + cnt
				skip = start
			default:
				skip = i + cnt
			}
		default:
			if start < i {
				buf = append(buf, s[start:i]...)
			}
			buf = append(buf, '\\')
			buf = append(buf, c)
			start = i + 1
		}
	}
	if start < len(s) {
		buf = append(buf, s[start:]...)
	}
	return append(buf, '"')
}
