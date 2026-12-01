// Copyright (c) 2026, Peter Ohler, All rights reserved.

package test

import (
	"testing"

	"github.com/ohler55/slip/sliptest"
)

func TestStringReadably(t *testing.T) {
	(&sliptest.Function{
		Source: `(format nil "~S" "a\u001eb\rc")`,
		Expect: `""a\u001eb\rc""`,
	}).Test(t)
}

func TestStringReadably2028(t *testing.T) {
	(&sliptest.Function{
		Source: `(format nil "~S" "a\u2028b\u2029c")`,
		Expect: `""a\u2028b\u2029c""`,
	}).Test(t)
}

func TestStringReadablyFFFD(t *testing.T) {
	(&sliptest.Function{
		Source: `(format nil "~S" "abc\ufffd")`,
		Expect: `""abc\ufffd""`,
	}).Test(t)
}

func TestStringReadably8(t *testing.T) {
	(&sliptest.Function{
		Source: `(format nil "~S" "a 𝄢 note")`,
		Expect: `""a 𝄢 note""`,
	}).Test(t)
}
