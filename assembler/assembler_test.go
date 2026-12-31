// Copyright 2016,2019 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package assembler

import (
	"bytes"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/ev3dev/lmsasm/ast"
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
	return New(fs, f).Assemble(&AssembleOptions{})
}

func TestResolveConstIntWithBadExpr(t *testing.T) {
	expr := ast.BadExpr{}
	_, err := resolveConstInt(&expr)
	if err == nil {
		t.Error("should have received error because expr is ast.BadExpr")
	}
}

func TestResolveConstIntWithIdentWithNilObj(t *testing.T) {
	expr := ast.Ident{}
	_, err := resolveConstInt(&expr)
	if err == nil {
		t.Error("should have received error because expr.Obj == nil")
	}
}

func TestResolveConstIntWithIdentWithInvalidObjKind(t *testing.T) {
	for kind := ast.Bad; kind <= ast.Lbl; kind++ {
		// ast.Con is the only valid kind, so don't test it here
		if kind == ast.Con {
			continue
		}

		obj := ast.Object{Kind: kind}
		expr := ast.Ident{Obj: &obj}
		_, err := resolveConstInt(&expr)
		if err == nil {
			t.Error("should have received error because expr.Obj.Kind is invalid")
		}
	}
}

func TestResolveConstIntWithIdentWithBadCon(t *testing.T) {
	obj := ast.Object{Kind: ast.Con}
	expr := ast.Ident{Obj: &obj}
	_, err := resolveConstInt(&expr)
	if err == nil {
		t.Error("should have received error because expr.Obj.Decl == nil")
	}

	obj.Decl = 0
	_, err = resolveConstInt(&expr)
	if err == nil {
		t.Error("should have received error because expr.Obj.Decl is not *ast.DefineSpec")
	}
}

func TestResolveConstIntWithIdentWithConWithDefineSpec(t *testing.T) {
	expected := int32(99)
	value := ast.BasicLit{Kind: token.INT, Value: fmt.Sprint(expected)}
	spec := ast.DefineSpec{Value: &value}
	obj := ast.Object{Kind: ast.Con, Decl: &spec}
	expr := ast.Ident{Obj: &obj}
	actual, err := resolveConstInt(&expr)
	if err != nil {
		t.Errorf("unexpected error: %v", err)
	}
	if actual != expected {
		t.Error("expecting to get back the same value we passed in")
	}
}

type literalInfo struct {
	lit    *ast.BasicLit
	want   []byte
	quirks QuirkFlags
}

var literals = []literalInfo{
	{&ast.BasicLit{Kind: token.INT, Value: "0"}, []byte{0x00}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "1"}, []byte{0x01}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "-1"}, []byte{0x3f}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "31"}, []byte{0x1F}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "-31"}, []byte{0x21}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "32"}, []byte{0x81, 0x20}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "-32"}, []byte{0x81, 0xe0}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "127"}, []byte{0x81, 0x7f}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "-127"}, []byte{0x81, 0x81}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "128"}, []byte{0x82, 0x80, 0x00}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "-128"}, []byte{0x82, 0x80, 0xff}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "32767"}, []byte{0x82, 0xff, 0x7f}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "-32767"}, []byte{0x82, 0x01, 0x80}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "32768"}, []byte{0x83, 0x00, 0x80, 0x00, 0x00}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "-32768"}, []byte{0x83, 0x00, 0x80, 0xff, 0xff}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "2147483647"}, []byte{0x83, 0xff, 0xff, 0xff, 0x7f}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "0x01"}, []byte{0x01}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "-2147483647"}, []byte{0x83, 0x01, 0x00, 0x00, 0x80}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "0xAAAAAAAA"}, []byte{0x83, 0xaa, 0xaa, 0xaa, 0xaa}, 0},
	{&ast.BasicLit{Kind: token.INT, Value: "0xFFFFFFFF"}, []byte{0x83, 0xff, 0xff, 0xff, 0xff}, 0},
	{&ast.BasicLit{Kind: token.FLOAT, Value: "0.0F"}, []byte{0x83, 0x00, 0x00, 0x00, 0x00}, 0},
	{&ast.BasicLit{Kind: token.FLOAT, Value: "0.0F"}, []byte{0x00}, OptimizeFloatConst},
	{&ast.BasicLit{Kind: token.FLOAT, Value: "1.0F"}, []byte{0x83, 0x00, 0x00, 0x80, 0x3f}, 0},
	{&ast.BasicLit{Kind: token.FLOAT, Value: "1.0F"}, []byte{0x83, 0x00, 0x00, 0x80, 0x3f}, OptimizeFloatConst},
	{&ast.BasicLit{Kind: token.FLOAT, Value: "-1.0F"}, []byte{0x83, 0x00, 0x00, 0x80, 0xbf}, 0},
	{&ast.BasicLit{Kind: token.FLOAT, Value: "-1.0F"}, []byte{0x83, 0x00, 0x00, 0x80, 0xbf}, OptimizeFloatConst},
	{&ast.BasicLit{Kind: token.STRING, Value: ""}, []byte{0x80, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: "test"}, []byte{0x80, 0x74, 0x65, 0x73, 0x74, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: "\\n"}, []byte{0x80, 0x0a, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: "\\q"}, []byte{0x80, 0x27, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: "\\r"}, []byte{0x80, 0x0d, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: "\\t"}, []byte{0x80, 0x09, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: "\\\\"}, []byte{0x80, 0x5c, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: `\\n`}, []byte{0x80, 0x5c, 0x6e, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: `\\\n`}, []byte{0x80, 0x5c, 0x0a, 0x00}, 0},
	{&ast.BasicLit{Kind: token.STRING, Value: "\\t\\t\\t\\t"}, []byte{0x80, 0x09, 0x09, 0x09, 0x09, 0x00}, 0},
}

func TestBasicLit(t *testing.T) {
	for _, tt := range literals {
		t.Run(tt.lit.Kind.String()+" "+tt.lit.Value, func(t *testing.T) {
			var inst *Instruction
			var err error
			switch tt.lit.Kind {
			case token.INT:
				inst, err = emitIntConst(tt.lit.Value, "", bytecodes.ParamTypeInt32)
			case token.FLOAT:
				inst, err = emitFloatConst(tt.lit.Value, "", bytecodes.ParamTypeFloat, tt.quirks)
			case token.STRING:
				inst, err = emitStringConst(tt.lit.Value, "", bytecodes.ParamTypeString)
			}
			if err != nil {
				t.Fatal(err)
			}
			if !bytes.Equal(inst.Bytes, tt.want) {
				t.Errorf("got % x, want % x", inst.Bytes, tt.want)
			}
		})
	}
}

// The .rbf files contain the expected output for each .lms file.
func TestOfficial(t *testing.T) {
	files, err := filepath.Glob("testdata/*/*.lms")
	if err != nil {
		t.Fatal(err)
	}
	if len(files) == 0 {
		t.Fatal("no test files")
	}
	scope, err := bytecodes.Scope("ev3", bytecodes.SupportTypeOfficial)
	if err != nil {
		t.Fatalf("failed to read bytecodes: %v", err)
	}
	for _, name := range files {
		t.Run(filepath.Base(name), func(t *testing.T) {
			fs := token.NewFileSet()
			f, err := parser.ParseFile(fs, name, nil, scope, parser.DeclarationErrors)
			if err != nil {
				t.Fatalf("failed to parse: %v", err)
			}
			p, err := New(fs, f).Assemble(&AssembleOptions{Version: 109, Quirks: OptimizeFloatConst})
			if err != nil {
				t.Fatalf("failed to assemble: %v", err)
			}
			var buf bytes.Buffer
			if err := p.Write(&buf); err != nil {
				t.Fatalf("failed to write: %v", err)
			}
			got := buf.Bytes()
			want, err := os.ReadFile(strings.TrimSuffix(name, ".lms") + ".rbf")
			if err != nil {
				t.Fatal(err)
			}
			if len(got) != len(want) {
				t.Fatalf("got %d bytes, want %d", len(got), len(want))
			}
			for i := range got {
				if got[i] != want[i] {
					t.Fatalf("byte 0x%04x = 0x%02x, want 0x%02x", i, got[i], want[i])
				}
			}
		})
	}
}

func TestMissingParameter(t *testing.T) {
	tests := []struct {
		name string
		code string
	}{
		{"opcode", "vmthread main { DATA8 x CP_EQ8(x,,x) }"},
		{"CALL", "vmthread main { DATA8 x CALL(sub,x,,x) }\nsubcall sub { IN_8 a IN_8 b IN_8 c }"},
		{"subcommand", "vmthread main { PROGRAM_INFO(OBJ_STOP,,0) }"},
		// layer, port, type, mode, format, PARNO, ...
		{"PARNO", "vmthread main { DATA8 x INPUT_READEXT(0,0,0,0,0,4,x,x,,x) }"},
		// DESTINATION, LENGTH, ...
		{"PARVALUES", "vmthread main { ARRAY8 x 2 INIT_BYTES(x,2,,0) }"},
		// layer, port, type, mode, PARNO, ...
		{"subcommand and PARNO", "vmthread main { DATA8 x INPUT_DEVICE(READY_SI,0,0,0,DATA_8,4,x,x,,x) }"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if _, err := assembleString(t, tt.code); err == nil {
				t.Error("expected an error because of the missing parameter")
			}

			// verify that test was valid
			code := strings.ReplaceAll(tt.code, ",,", ",0,")
			if _, err := assembleString(t, code); err != nil {
				t.Errorf("unexpected error: %v", err)
			}
		})
	}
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

func TestCall(t *testing.T) {
	manyParams := strings.Repeat("IN_8 a%d\n", 256)
	for i := range 256 {
		manyParams = strings.Replace(manyParams, "%d", fmt.Sprint(i), 1)
	}

	tests := []struct {
		name string
		code string
		want []byte // bytes of the first object, nil if there should be an error
	}{
		{"subcall", "vmthread main { CALL(s,3) }\nsubcall s { IN_8 a }", []byte{0x09, 2, 1, 3, 0x0a}},
		{"define", "define d s\nvmthread main { CALL(d,3) }\nsubcall s { IN_8 a }", []byte{0x09, 2, 1, 3, 0x0a}},
		{"labeled parameter", "vmthread main { CALL(s,3) }\nsubcall s { l: IN_8 a }", []byte{0x09, 2, 1, 3, 0x0a}},
		// only CALL has a parameter count
		{"other opcode", "vmthread main { OBJECT_START(s) }\nsubcall s { }", []byte{0x05, 2, 0x0a}},
		{"define with missing argument", "define d s\nvmthread main { CALL(d) }\nsubcall s { IN_8 a }", nil},
		{"literal", "vmthread main { CALL(1) }", nil},
		{"variable", "vmthread main { DATA16 x CALL(x) }", nil},
		{"vmthread", "vmthread main { CALL(t) }\nvmthread t { }", nil},
		{"unknown", "vmthread main { CALL(s) }", nil},
		{"too many parameters", "vmthread main { CALL(s) }\nsubcall s { " + manyParams + " }", nil},
		{"jump to object", "vmthread main { JR(main) }", nil},
		{"jump to subcommand", "vmthread main { JR(PLAY) }", nil},
		{"jump to enum member", "vmthread main { JR(STOP) }", nil},
		{"parentheses", "vmthread main { CALL((s)) }\nsubcall s { }", []byte{0x09, 2, 0, 0x0a}},

		// The same name can be used for more than one thing.
		{"label is subcommand", "vmthread main { PLAY: JR(PLAY) }", []byte{0x40, 0x82, 0xfc, 0xff, 0x0a}},
		{"label is enum member", "vmthread main { STOP: JR(STOP) }", []byte{0x40, 0x82, 0xfc, 0xff, 0x0a}},
		{"label after jump is subcommand", "vmthread main { JR(PLAY) PLAY: }", []byte{0x40, 0x82, 0, 0, 0x0a}},
		{"label is object", "vmthread main { main: JR(main) }", []byte{0x40, 0x82, 0xfc, 0xff, 0x0a}},
		{"label is define", "define x 1\nvmthread main { x: JR(x) }", []byte{0x40, 0x82, 0xfc, 0xff, 0x0a}},
		{"object is enum member", "vmthread main { OBJECT_START(START) }\nvmthread START { }", []byte{0x05, 2, 0x0a}},
		{"object is subcommand", "vmthread main { CALL(REPEAT) }\nsubcall REPEAT { }", []byte{0x09, 2, 0, 0x0a}},
		{"object is label", "vmthread main { x: OBJECT_START(x) }\nvmthread x { }", []byte{0x05, 2, 0x0a}},
		{"subcommand is object", "vmthread BREAK { SOUND(BREAK) }", []byte{0x94, 0, 0x0a}},
		{"object in parentheses", "vmthread main { OBJECT_START((START)) }\nvmthread START { }", []byte{0x05, 2, 0x0a}},
		{"object with bang", "vmthread main { OBJECT_START(!START) }\nvmthread START { }", []byte{0x05, 2, 0x0a}},
		{"built-in before object", "define x START\nvmthread main { OBJECT_START(x) }\nvmthread START { }", []byte{0x05, 8, 0x0a}},
		{"label in define", "define x l\nvmthread main { l: JR(x) }", nil},
		{"subcommand and label in define", "define x PLAY\nvmthread main { PLAY: JR(x) }", nil},
		{"subcall in parentheses", "vmthread main { CALL((REPEAT)) }\nsubcall REPEAT { }", []byte{0x09, 2, 0, 0x0a}},
		{"subcall in define", "define x REPEAT\nvmthread main { CALL(x) }\nsubcall REPEAT { }", nil},
		{"label in parentheses", "vmthread main { PLAY: JR((PLAY)) }", []byte{0x40, 0x82, 0xfc, 0xff, 0x0a}},
		{"label with bang", "vmthread main { PLAY: JR(!PLAY) }", []byte{0x40, 0x82, 0xfc, 0xff, 0x0a}},
		{"label with plus", "vmthread main { PLAY: JR(+PLAY) }", []byte{0x40, 0x82, 0xfc, 0xff, 0x0a}},
		{"label is variable with bang", "vmthread main { DATA32 x x: JR(!x) }", []byte{0x40, 0x82, 0xfc, 0xff, 0x0a}},
		// the object has to be declared first to hide the opcode
		{"object is opcode", "vmthread SLEEP { }\nvmthread main { SLEEP() }", []byte{0x0a}},
		{"define is opcode", "define SLEEP 1\nvmthread main { SLEEP() }", []byte{0x0b, 0x0a}},
		{"variable is opcode", "vmthread main { DATA8 SLEEP SLEEP() }", []byte{0x0b, 0x0a}},
		{"object is not an opcode", "vmthread main { main() }", nil},
		{"subcommand is not an opcode", "vmthread main { PLAY() }", nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			p, err := assembleString(t, tt.code)
			if tt.want == nil {
				if err == nil {
					t.Error("expected an error")
				}
				return
			}
			if err != nil {
				t.Fatal(err)
			}
			var got []byte
			for _, i := range p.Objects[0].Instructions {
				got = append(got, i.Bytes...)
			}
			if !bytes.Equal(got, tt.want) {
				t.Errorf("got % x, want % x", got, tt.want)
			}
		})
	}
}

// Checks which constants can be used as an argument of a subcall.
func TestConstArgument(t *testing.T) {
	tests := []struct {
		param string
		arg   string
		want  []byte // nil if there should be an error
	}{
		{"IN_8 a", "127", []byte{0x81, 0x7f}},
		{"IN_8 a", "128", nil},
		{"IN_8 a", "-128", []byte{0x82, 0x80, 0xff}},
		{"IN_8 a", "-129", nil},
		{"IN_16 a", "32767", []byte{0x82, 0xff, 0x7f}},
		{"IN_16 a", "32768", nil},
		{"IN_16 a", "-32768", []byte{0x83, 0x00, 0x80, 0xff, 0xff}},
		{"IN_16 a", "-32769", nil},
		{"IN_32 a", "0xFFFFFFFF", []byte{0x83, 0xff, 0xff, 0xff, 0xff}},
		{"IN_32 a", "0x100000000", nil},
		{"IN_32 a", "4294967295", nil},
		{"IN_F a", "1", nil},

		// hex literals can use all of the bits
		{"IN_8 a", "0x80", []byte{0x82, 0x80, 0x00}},
		{"IN_8 a", "0xFF", []byte{0x82, 0xff, 0x00}},
		{"IN_8 a", "!0xFF", []byte{0x82, 0xff, 0x00}},
		{"IN_8 a", "0x100", nil},
		{"IN_8 a", "-0x81", nil},
		{"IN_8 a", "hex", []byte{0x82, 0xaa, 0x00}},
		{"IN_16 a", "0xFFFF", []byte{0x83, 0xff, 0xff, 0x00, 0x00}},
		{"IN_16 a", "0x10000", nil},

		// the VM uses these values for "not a number"
		{"IN_8 a", "DATA8_NAN", []byte{0x82, 0x80, 0xff}},
		{"IN_16 a", "DATA16_NAN", []byte{0x83, 0x00, 0x80, 0xff, 0xff}},
		{"IN_32 a", "DATA32_NAN", []byte{0x83, 0x00, 0x00, 0x00, 0x80}},
		{"IN_32 a", "!DATA32_NAN", []byte{0x83, 0x00, 0x00, 0x00, 0x80}},

		// constants can't be used for out parameters
		{"OUT_16 a", "0", nil},
		{"OUT_16 a", "-1", nil},
		{"OUT_16 a", "+1", nil},
		{"OUT_16 a", "(1 + 2)", nil},
		{"OUT_16 a", "number", nil},
		{"OUT_16 a", "DATA8_MAX", nil},
		{"OUT_16 a", "STOP", nil},
		{"OUT_16 a", "s", nil},
		{"OUT_16 a", "object", nil},
		{"OUT_16 a", "PLAY", nil},
		{"OUT_16 a", "subcommand", nil},
		{"OUT_16 a", "label", nil},
		{"OUT_16 a", "!0", []byte{0x00}},
		{"OUT_F a", "1.5F", nil},
		{"OUT_F a", "-1.5F", nil},
		{"OUT_S a 2", "'a'", nil},
		{"OUT_16 a", "alias", []byte{0x60}},

		// numbers can be used for inout parameters, but not strings
		{"IO_16 a", "0", []byte{0x00}},
		{"IO_16 a", "(0)", []byte{0x00}},
		{"IO_16 a", "-1", []byte{0x3f}},
		{"IO_16 a", "(1 + 2)", []byte{0x03}},
		{"IO_16 a", "number", []byte{0x05}},
		{"IO_16 a", "DATA8_MAX", []byte{0x81, 0x7f}},
		{"IO_16 a", "STOP", []byte{0x04}},
		{"IO_16 a", "32768", nil},
		{"IO_F a", "1.5F", []byte{0x83, 0x00, 0x00, 0xc0, 0x3f}},
		{"IO_F a", "float", []byte{0x83, 0x00, 0x00, 0xc0, 0x3f}},
		{"IO_F a", "1", nil},
		{"IO_S a 2", "'a'", nil},
		{"IO_S a 2", "string", nil},
		{"IO_S a 2", "0", nil},
	}
	for _, tt := range tests {
		t.Run(tt.param+" "+tt.arg, func(t *testing.T) {
			p, err := assembleString(t, `define number 5
define hex 0xAA
define float 1.5F
define string 'a'
define object s
define subcommand PLAY
DATA16 variable
define alias variable
vmthread main { label: CALL(s,`+tt.arg+`) }
subcall s { `+tt.param+` }`)
			if tt.want == nil {
				if err == nil {
					t.Error("expected an error")
				}
				return
			}
			if err != nil {
				t.Fatal(err)
			}
			// the opcode, the subcall and the number of parameters come first
			if got := p.Objects[0].Instructions[3].Bytes; !bytes.Equal(got, tt.want) {
				t.Errorf("got % x, want % x", got, tt.want)
			}
		})
	}
}

// These used to silently wrap around.
func TestOverflow(t *testing.T) {
	nops := func(n int) string { return strings.Repeat("NOP()\n", n) }
	tests := []struct {
		name string
		code string
		ok   bool
	}{
		{"negative size", "ARRAY8 x (0 - 5)", false},
		{"biggest array", "ARRAY32 x 0x1fffffff", true},
		{"array too big", "ARRAY32 x 0x20000000", false},
		{"total too big", "ARRAY8 x 0x7fffffff\nDATA8 y", false},
		{"local total too big", "vmthread main { ARRAY8 x 0x7fffffff DATA8 y }", false},
		{"constant too big", "ARRAY8 x (65536 * 65536)", false},
		{"biggest string parameter", "subcall s { IN_S x 255 }", true},
		{"string parameter too big", "subcall s { IN_S x 256 }", false},
		{"longest forward jump", "vmthread main { JR(l)\n" + nops(32767) + "l: }", true},
		{"forward jump too long", "vmthread main { JR(l)\n" + nops(32768) + "l: }", false},
		{"longest backward jump", "vmthread main { l:\n" + nops(32764) + "JR(l) }", true},
		{"backward jump too long", "vmthread main { l:\n" + nops(32765) + "JR(l) }", false},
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

func TestQuirks(t *testing.T) {
	const code = `
vmthread a { l: JR(l) }
vmthread b { l: JR(l) }
`
	scope, err := bytecodes.Scope("ev3", bytecodes.SupportTypeOfficial)
	if err != nil {
		t.Fatal(err)
	}
	const (
		headers = 16 + 2*12
		long    = "\x40\x82\xfc\xff\x0a" // offset is always 2 bytes
		short   = "\x40\x3e\x0a"
	)
	tests := []struct {
		name    string
		quirks  QuirkFlags
		want    string
		offsets [2]int32
	}{
		{"none", 0, long + long, [2]int32{headers, headers + 5}},
		{"labels", OptimizeLabels, short + short, [2]int32{headers, headers + 3}},
		{"duplicate objects", OptimizeDuplicateObjects, long, [2]int32{headers, headers}},
		{"both", OptimizeLabels | OptimizeDuplicateObjects, short, [2]int32{headers, headers}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			fs := token.NewFileSet()
			f, err := parser.ParseFile(fs, "test.lms", code, scope, parser.DeclarationErrors)
			if err != nil {
				t.Fatal(err)
			}
			p, err := New(fs, f).Assemble(&AssembleOptions{Quirks: tt.quirks})
			if err != nil {
				t.Fatal(err)
			}
			for i, o := range p.Objects {
				if o.Offset != tt.offsets[i] {
					t.Errorf("object %d: offset = %d, want %d", i, o.Offset, tt.offsets[i])
				}
			}
			var buf bytes.Buffer
			if err := p.Write(&buf); err != nil {
				t.Fatal(err)
			}
			if int(p.Size) != buf.Len() {
				t.Errorf("size = %d, but wrote %d bytes", p.Size, buf.Len())
			}
			if got := string(buf.Bytes()[headers:]); got != tt.want {
				t.Errorf("got % x, want % x", got, tt.want)
			}
		})
	}
}

func TestHandleOffset(t *testing.T) {
	tests := []struct {
		offset int
		want   []byte
	}{
		{2, []byte{0xf1, 2}},
		{126, []byte{0xf1, 126}},
		{128, []byte{0xf2, 0x80, 0x00}},
		{40000, []byte{0xf2, 0x40, 0x9c}},
		{65534, []byte{0xf2, 0xfe, 0xff}},
		{65536, []byte{0xf3, 0x00, 0x00, 0x01, 0x00}},
	}
	for _, tt := range tests {
		t.Run(fmt.Sprint(tt.offset), func(t *testing.T) {
			p, err := assembleString(t, fmt.Sprintf("ARRAY8 a %d\nHANDLE h\nDATA8 x\nvmthread main { MOVE8_8(@h,x) }", tt.offset))
			if err != nil {
				t.Fatal(err)
			}
			if got := p.Objects[0].Instructions[1].Bytes; !bytes.Equal(got, tt.want) {
				t.Errorf("got % x, want % x", got, tt.want)
			}
		})
	}
}

func TestCallParameterCount(t *testing.T) {
	tests := []struct {
		count int
		want  []byte
	}{
		{0, []byte{0}},
		{31, []byte{31}},
		{32, []byte{0x81, 32}},
		{127, []byte{0x81, 127}},
		{128, []byte{0x82, 128, 0}},
		{255, []byte{0x82, 255, 0}},
	}
	for _, tt := range tests {
		t.Run(fmt.Sprint(tt.count), func(t *testing.T) {
			var params strings.Builder
			for i := range tt.count {
				fmt.Fprintf(&params, "IN_8 a%d\n", i)
			}
			code := "vmthread main { CALL(s" + strings.Repeat(",1", tt.count) + ") }\nsubcall s {\n" + params.String() + "}"
			p, err := assembleString(t, code)
			if err != nil {
				t.Fatal(err)
			}
			// the opcode and the index of the object come first
			if got := p.Objects[0].Instructions[2].Bytes; !bytes.Equal(got, tt.want) {
				t.Errorf("caller: got % x, want % x", got, tt.want)
			}
			// this one is not encoded the same way as an argument
			if got := p.Objects[1].Instructions[0].Bytes; !bytes.Equal(got, []byte{byte(tt.count)}) {
				t.Errorf("subcall: got % x, want %02x", got, tt.count)
			}
		})
	}
}

// Checks that each jump ends up at the right place after changing its size.
func TestOptimizeLabels(t *testing.T) {
	nops := func(n int) string { return strings.Repeat("NOP()\n", n) }
	tests := []struct {
		name string
		body string
		want []byte // without NOP
	}{
		{"forward", "JR(a) NOP() a:", []byte{0x40, 1, 0x0a}},
		// optimizing the second jump also makes the first one shorter
		{"forward over jump", "JR(a) JR(b) a: NOP() b:", []byte{0x40, 2, 0x40, 1, 0x0a}},
		{"backward over jump", "a: NOP() JR(b) b: JR(a)", []byte{0x40, 0, 0x40, 0x3b, 0x0a}},
		{"1 byte", "JR(a) " + nops(100) + "a:", []byte{0x40, 0x81, 100, 0x0a}},
		{"2 bytes", "JR(a) " + nops(300) + "a:", []byte{0x40, 0x82, 0x2c, 0x01, 0x0a}},
		// needs to be a special case because lcBytes() would use 4 bytes
		{"longest backward", "a: " + nops(32764) + "JR(a)", []byte{0x40, 0x82, 0x00, 0x80, 0x0a}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			scope, err := bytecodes.Scope("ev3", bytecodes.SupportTypeOfficial)
			if err != nil {
				t.Fatal(err)
			}
			fs := token.NewFileSet()
			f, err := parser.ParseFile(fs, "test.lms", "vmthread main {\n"+tt.body+"\n}", scope, parser.DeclarationErrors)
			if err != nil {
				t.Fatal(err)
			}
			p, err := New(fs, f).Assemble(&AssembleOptions{Quirks: OptimizeLabels})
			if err != nil {
				t.Fatal(err)
			}
			var got []byte
			size := 16 + 12
			for _, i := range p.Objects[0].Instructions {
				size += len(i.Bytes)
				if !bytes.Equal(i.Bytes, []byte{0x01}) || i.Desc != "opcode" {
					got = append(got, i.Bytes...)
				}
			}
			if !bytes.Equal(got, tt.want) {
				t.Errorf("got % x, want % x", got, tt.want)
			}
			if int(p.Size) != size {
				t.Errorf("size = %d, want %d", p.Size, size)
			}
		})
	}
}

// Not all subcommands are supported by all VMs.
func TestUnsupportedSubcommand(t *testing.T) {
	tests := []struct {
		support bytecodes.SupportType
		ok      bool
	}{
		{bytecodes.SupportTypeOfficial, true},
		{bytecodes.SupportTypeXtended, false},
	}
	for _, tt := range tests {
		// it doesn't matter if there is an object with the same name
		for _, code := range []string{
			"vmthread main { UI_DRAW(RECT,1,2,3,4,5) }",
			"vmthread RECT { UI_DRAW(RECT,1,2,3,4,5) }",
		} {
			scope, err := bytecodes.Scope("ev3", tt.support)
			if err != nil {
				t.Fatal(err)
			}
			fs := token.NewFileSet()
			f, err := parser.ParseFile(fs, "test.lms", code, scope, parser.DeclarationErrors)
			if err != nil {
				t.Fatal(err)
			}
			_, err = New(fs, f).Assemble(&AssembleOptions{})
			if ok := err == nil; ok != tt.ok {
				t.Errorf("%s: %s: got error %v, want ok = %v", tt.support, code, err, tt.ok)
			}
		}
	}
}
