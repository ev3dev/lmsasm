// Copyright 2026 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package parser

import (
	"testing"

	"github.com/ev3dev/lmsasm/ast"
	"github.com/ev3dev/lmsasm/scanner"
	"github.com/ev3dev/lmsasm/token"
)

func TestErrorPosition(t *testing.T) {
	tests := []struct {
		name string
		src  string
		want string
	}{
		{"start of file", "bogus", "test.lms:1:1"},
		{"indented", "define x 1\n  bogus", "test.lms:2:3"},
		{"redeclared", "DATA8 abc\nDATA8 abc", "test.lms:2:7"},
		{"end of file", "define x", "test.lms:1:9"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			_, err := ParseFile(token.NewFileSet(), "test.lms", tt.src, nil, DeclarationErrors)
			list, ok := err.(scanner.ErrorList)
			if !ok {
				t.Fatalf("got error %v, want scanner.ErrorList", err)
			}
			if got := list[0].Pos.String(); got != tt.want {
				t.Errorf("got %v, want %v", got, tt.want)
			}
		})
	}
}

// Each node should cover exactly the source code it was parsed from.
func TestNodePosition(t *testing.T) {
	const src = "vmthread main { OP(abc,-1,(2 + 3)) }"
	want := []string{
		"OP(abc,-1,(2 + 3))",
		"abc", "-1", "1", "(2 + 3)", "2 + 3", "2", "3",
	}

	fs := token.NewFileSet()
	f, err := ParseFile(fs, "test.lms", src, nil, 0)
	if err != nil {
		t.Fatal(err)
	}
	var got []string
	for _, stmt := range f.Decls[0].(*ast.ObjDecl).Body {
		ast.Inspect(stmt, func(n ast.Node) bool {
			if n != nil {
				got = append(got, src[fs.Position(n.Pos()).Offset:fs.Position(n.End()).Offset])
			}
			return true
		})
	}
	if len(got) != len(want) {
		t.Fatalf("got %q, want %q", got, want)
	}
	for i := range want {
		if got[i] != want[i] {
			t.Errorf("node %d: got %q, want %q", i, got[i], want[i])
		}
	}
}

func TestEmptyObjectEnd(t *testing.T) {
	f, err := ParseFile(token.NewFileSet(), "test.lms", "vmthread main { }", nil, 0)
	if err != nil {
		t.Fatal(err)
	}
	if end := f.End(); !end.IsValid() {
		t.Error("expected a valid position")
	}
}
