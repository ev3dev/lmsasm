// Copyright 2026 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package assembler

import (
	"testing"

	"github.com/ev3dev/lmsasm/bytecodes"
	"github.com/ev3dev/lmsasm/parser"
	"github.com/ev3dev/lmsasm/token"
)

// assembleString assembles code using the official EV3 bytecodes.
func assembleString(t *testing.T, code string) (Program, error) {
	t.Helper()
	scope, err := bytecodes.Scope("ev3", bytecodes.SupportTypeOfficial)
	if err != nil {
		t.Fatalf("failed to read bytecodes: %v", err)
	}
	fs := token.NewFileSet()
	f, err := parser.ParseFile(fs, "test.lms", code, scope, parser.DeclarationErrors)
	if err != nil {
		t.Fatalf("failed to parse: %v", err)
	}
	return NewAssembler(fs, f).Assemble(&AssembleOptions{})
}

func TestVariableSize(t *testing.T) {
	tests := []struct {
		decl string
		want int32
	}{
		{"DATA8 x", 1},
		{"DATA16 x", 2},
		{"DATA32 x", 4},
		{"DATAF x", 4},
		{"HANDLE x", 2},
		{"DATAS x 10", 10},
		{"ARRAY8 x 10", 10},
		{"ARRAY16 x 10", 20},
		{"ARRAY32 x 10", 40},
		{"ARRAYF x 10", 40},
	}
	for _, tt := range tests {
		t.Run(tt.decl, func(t *testing.T) {
			p, err := assembleString(t, tt.decl+"\nvmthread main {\n"+tt.decl+"\n}")
			if err != nil {
				t.Fatal(err)
			}
			if p.GlobalSize != tt.want {
				t.Errorf("global size = %d, want %d", p.GlobalSize, tt.want)
			}
			if got := p.Objects[0].LocalSize; got != tt.want {
				t.Errorf("local size = %d, want %d", got, tt.want)
			}
		})
	}
}

func TestOverflow(t *testing.T) {
	tests := []struct {
		name string
		code string
		ok   bool
	}{
		{"biggest array", "ARRAY32 x 0x1fffffff", true},
		{"array too big", "ARRAY32 x 0x20000000", false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			_, err := assembleString(t, tt.code)
			if ok := err == nil; ok != tt.ok {
				t.Errorf("got error %v, want ok = %v", err, tt.ok)
			}
		})
	}
}
