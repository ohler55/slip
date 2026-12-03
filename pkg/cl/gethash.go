// Copyright (c) 2023, Peter Ohler, All rights reserved.

package cl

import "github.com/ohler55/slip"

func init() {
	slip.Define(
		func(args slip.List) slip.Object {
			f := Gethash{Function: slip.Function{Name: "gethash", Args: args}}
			f.Self = &f
			return &f
		},
		&slip.FuncDoc{
			Name: "gethash",
			Args: []*slip.DocArg{
				{
					Name: "key",
					Type: "object",
					Text: "The key for the _hash-table_ entry.",
				},
				{
					Name: "hash-table",
					Type: "hash-table",
					Text: "The _hash-table_ to get the value associated with the _key_.",
				},
				{Name: "&optional"},
				{
					Name: "default",
					Type: "object",
					Text: "A default value returned if no entry was present at the _key_ slot.",
				},
			},
			Return: "object, boolean",
			Text:   `__gethash__ returns the value associated with the _key_ or _default_ if not in the _hash-table_.`,
			Examples: []string{
				"(setq table (make-hash-table))",
				"(gethash 'a table) => nil, nil",
				"(setf (gethash 'a table) 1) => 1",
				"(gethash 'a table) => 1, t",
			},
		}, &slip.CLPkg)
}

// Gethash represents the gethash function.
type Gethash struct {
	slip.Function
}

// Call the function with the arguments provided.
func (f *Gethash) Call(s *slip.Scope, args slip.List, depth int) (result slip.Object) {
	slip.CheckArgCount(s, depth, f, args, 2, 3)
	ht, ok := args[1].(slip.HashTable)
	if !ok {
		slip.TypePanic(s, depth, "hash-table", args[1], "hash-table")
	}
	v, has := ht[args[0]]
	var ho slip.Object
	if has {
		ho = slip.True
	} else if 2 < len(args) {
		v = args[2]
	}
	return slip.Values{v, ho}
}

// Place a value in the first position of a list or cons.
func (f *Gethash) Place(s *slip.Scope, args slip.List, value slip.Object) {
	slip.CheckArgCount(s, 0, f, args, 2, 2)
	ht, ok := args[1].(slip.HashTable)
	if !ok {
		slip.TypePanic(s, 0, "hash-table", args[1], "hash-table")
	}
	ht[args[0]] = value
}
