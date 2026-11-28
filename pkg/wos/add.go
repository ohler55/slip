// Copyright (c) 2026, Peter Ohler, All rights reserved.

package wos

import (
	"fmt"

	"github.com/ohler55/slip"
	"github.com/ohler55/slip/pkg/flavors"
)

type addCaller struct{}

func (caller addCaller) Call(s *slip.Scope, args slip.List, depth int) slip.Object {
	self := s.Get("self").(*flavors.Instance)
	self.Any = self.Any.(ordered).add(s, depth, args)

	return nil
}

func (caller addCaller) FuncDocs() *slip.FuncDoc {
	return &slip.FuncDoc{
		Name: ":add",
		Text: `Adds multiple key values to the wos.
A number of key value combinations are accepted. The _key-values_ can be
alternating key and value, a list of alternating key and value, multiple lists
of key and value, or a list of lists of key value lists. The various ways of
representing key and value pairs can be intermixed as well. Examples of
supported representations are:
  2 'two 3 'three
  '(2 two) '(3 three)
  '(2 . two) '(3 . three)
`,
		Args: []*slip.DocArg{
			{Name: "&rest"},
			{
				Name: "key-values",
				Type: "object",
				Text: `Keys and values to add to the wos.`,
			},
		},
		Return: "nil",
	}
}

func defAdd() {
	slip.Define(
		func(args slip.List) slip.Object {
			f := add{Function: slip.Function{Name: "wos-add", Args: args}}
			f.Self = &f
			return &f
		},
		&slip.FuncDoc{
			Name: "wos-add",
			Args: []*slip.DocArg{
				{
					Name: "wos",
					Type: "wos",
					Text: "The _wos_ to add key values to.",
				},
				{Name: "&rest"},
				{
					Name: "key-values",
					Type: "object",
					Text: `TBD.`,
				},
			},
			Return: "object",
			Text: `Adds multiple key values to the wos.
A number of key value combinations are accepted. The _key-values_ can be
alternating key and value, a list of alternating key and value, multiple lists
of key and value, or a list of lists of key value lists. The various ways of
representing key and value pairs can be intermixed as well. Examples of
supported representations are:
  2 'two 3 'three
  '(2 two) '(3 three)
  '(2 . two) '(3 . three)


This is the same as the _:add_ method of the _wos-flavor_ except none of the method's
daemons are invoked hence it add a slight performance advantage.`,
			Examples: []string{
				`(setq wos (make-instance 'wos-flavor))`,
				`(wos-add wos 3 'three '(2 two 4 four) '((5 five) (1 one)))`,
				`(length wos) => 5`,
			},
		}, &Pkg)
}

type add struct {
	slip.Function
}

// Call the the function with the arguments provided.
func (f *add) Call(s *slip.Scope, args slip.List, depth int) slip.Object {
	slip.CheckArgCount(s, depth, f, args, 1, -1)
	self, ok := args[0].(*flavors.Instance)
	if !ok || self.Type != flavor {
		slip.TypePanic(s, depth, "wos", args[0], "wos")
	}
	self.Any = self.Any.(ordered).add(s, depth, args[1:])

	return nil
}

func (or ordered) add(s *slip.Scope, depth int, kvs ...slip.Object) ordered {
	fmt.Printf("*** kvs: %T %s\n", kvs, kvs)
	for i := 0; i < len(kvs); i++ {
		switch kv := kvs[i].(type) {
		case slip.Fixnum:
			i++
			// if len(kvs) <= i {
			// 	slip.ErrorPanic(s, depth, "missing value for key %d", kv)
			// }
			// or = append(or, entry{key: uint64(kv), value: kvs[i]})
			// fmt.Printf("*** or: %v\n", or)
		case slip.List:
			// TBD can be a list of 2 as a cons or a list of key value
			//  can also be pairs of key value, use this function on the list
			// maybe call add again on anything but a cons

		default:
			slip.TypePanic(s, depth, "key-value", kv, "fixnum", "list", "cons")
		}
	}
	or.sort()

	return or
}
