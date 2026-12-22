// Copyright 2026 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package assembler

import (
	"bytes"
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

func TestImplicitReturn(t *testing.T) {
	const (
		opReturn    = 0x08
		opObjectEnd = 0x0a
	)
	tests := []struct {
		name string
		body string
		want []byte // the last bytes of the object
	}{
		{"empty", "", []byte{0, opReturn, opObjectEnd}},
		{"no return", "NOP()", []byte{0x01, opReturn, opObjectEnd}},
		{"explicit return", "NOP() RETURN()", []byte{0x01, opReturn, opObjectEnd}},
		{"labeled return", "NOP() l: RETURN()", []byte{0x01, opReturn, opObjectEnd}},
		// argument has same value as the RETURN opcode
		{"argument is 8", "UI_DRAW(FILLWINDOW,0,0,8)", []byte{0, 0, 8, opReturn, opObjectEnd}},
		// the jump needs to land on a RETURN
		{"label after return", "JR(l) RETURN() l:", []byte{opReturn, opReturn, opObjectEnd}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			p, err := assembleString(t, "subcall s {\n"+tt.body+"\n}")
			if err != nil {
				t.Fatal(err)
			}
			var got []byte
			for _, i := range p.Objects[0].Instructions {
				got = append(got, i.Bytes...)
			}
			if !bytes.HasSuffix(got, tt.want) {
				t.Errorf("got % x, want suffix % x", got, tt.want)
			}
		})
	}
}

// These used to crash instead of returning an error.
func TestInvalidCode(t *testing.T) {
	tests := []struct {
		name string
		code string
	}{
		{"argument for opcode without parameters", "vmthread main { NOP(1) }"},
		{"arguments for opcode without parameters", "vmthread main { NOP(1,2) }"},
		{"CALL with literal", "vmthread main { CALL(1,2) }"},
		{"CALL with expression", "vmthread main { CALL((1+2),2) }"},
		{"divide by zero", "ARRAY8 x (1/0)"},
		{"define refers to itself", "define x x\nARRAY8 y x"},
		{"unused define refers to itself", "define x (x + 1)"},
		{"define refers to itself indirectly", "define x y\ndefine y z\ndefine z x\nvmthread main { UI_WRITE(VALUE8,x) }"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if _, err := assembleString(t, tt.code); err == nil {
				t.Error("expected an error")
			} else {
				t.Log(err)
			}
		})
	}
}

func TestOperatorPrecedence(t *testing.T) {
	tests := []struct {
		expr string
		want int32
	}{
		{"(1 + 2 * 3)", 7},
		{"(2 * 3 + 1)", 7},
		{"((1 + 2) * 3)", 9},
		{"(20 - 12 / 4)", 17},
		{"(10 - 2 - 3)", 5},
		{"(100 / 10 / 5)", 2},
		{"(1 + 2 * 3 - 4 / 2)", 5},
	}
	for _, tt := range tests {
		t.Run(tt.expr, func(t *testing.T) {
			p, err := assembleString(t, "ARRAY8 x "+tt.expr)
			if err != nil {
				t.Fatal(err)
			}
			if p.GlobalSize != tt.want {
				t.Errorf("got %d, want %d", p.GlobalSize, tt.want)
			}
		})
	}
}

func TestCallArgumentCount(t *testing.T) {
	tests := []struct {
		args string
		ok   bool
	}{
		{"s", false},
		{"s,1", false},
		{"s,1,2", true},
		{"s,1,2,3", false},
	}
	for _, tt := range tests {
		t.Run(tt.args, func(t *testing.T) {
			_, err := assembleString(t, "vmthread main { CALL("+tt.args+") }\nsubcall s { IN_8 a IN_8 b }")
			if ok := err == nil; ok != tt.ok {
				t.Errorf("got error %v, want ok = %v", err, tt.ok)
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
