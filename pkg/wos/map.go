// Copyright (c) 2026, Peter Ohler, All rights reserved.

package wos

import (
	"github.com/ohler55/slip"
	"github.com/ohler55/slip/pkg/cl"
	"github.com/ohler55/slip/pkg/flavors"
)

type mapCaller struct{}

func (caller mapCaller) Call(s *slip.Scope, args slip.List, depth int) slip.Object {
	self := s.Get("self").(*flavors.Instance)
	slip.MethodArgCountCheck(s, depth, self, ":map", len(args), 1, 1)

	d2 := depth + 1
	fun := cl.ResolveToCaller(s, args[0], d2)
	for _, e := range self.Any.(ordered) {
		_ = fun.Call(s, slip.List{slip.Fixnum(e.key), e.value}, d2)
	}
	return nil
}

func (caller mapCaller) FuncDocs() *slip.FuncDoc {
	return &slip.FuncDoc{
		Name: ":map",
		Text: `Applies _function_ to each element is the wos.`,
		Args: []*slip.DocArg{
			{
				Name: "function",
				Type: "function",
				Text: `A functions that takes two arguments, a key and a value.`,
			},
		},
		Return: "nil",
	}
}

func defMap() {
	slip.Define(
		func(args slip.List) slip.Object {
			f := mapwos{Function: slip.Function{Name: "mapwos", Args: args}}
			f.Self = &f
			return &f
		},
		&slip.FuncDoc{
			Name: "mapwos",
			Args: []*slip.DocArg{
				{
					Name: "wos",
					Type: "wos",
					Text: "The _wos_ to iterate over.",
				},
				{
					Name: "function",
					Type: "function",
					Text: `A functions that takes two arguments, a key and a value.`,
				},
			},
			Return: "nil",
			Text: `__mapwos__ applies _function_ to each element is the wos.

This is the same as the _:map_ method of the _wos-flavor_ except none of the method's
daemons are invoked hence it map a slight performance advantage.`,
			Examples: []string{
				`(let ((wos (make-instance 'wos-flavor))`,
				`      result)`,
				`  (wos-set wos 3 "three")`,
				`  (wos-set wos 2 "two")`,
				`  (wos-map (lambda (k, v) (addf result (list k v))) wos)`,
				`  result) => ((2 "two") (3 "three"))`,
			},
		}, &Pkg)
}

type mapwos struct {
	slip.Function
}

// Call the the function with the arguments provided.
func (f *mapwos) Call(s *slip.Scope, args slip.List, depth int) slip.Object {
	slip.CheckArgCount(s, depth, f, args, 2, 2)
	self, ok := args[1].(*flavors.Instance)
	if !ok || self.Type != flavor {
		slip.TypePanic(s, depth, "wos", args[0], "wos")
	}
	d2 := depth + 1
	fun := cl.ResolveToCaller(s, args[0], d2)
	for _, e := range self.Any.(ordered) {
		_ = fun.Call(s, slip.List{slip.Fixnum(e.key), e.value}, d2)
	}
	return nil
}
