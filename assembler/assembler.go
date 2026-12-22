// Copyright 2016,2019 David Lechner <david@lechnology.com>
// Copyright 2019 LEGO System A/S
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package assembler

import (
	"bytes"
	"encoding/binary"
	"errors"
	"fmt"
	"io"
	"math"
	"strconv"
	"strings"

	"github.com/ev3dev/lmsasm/ast"
	"github.com/ev3dev/lmsasm/bytecodes"
	"github.com/ev3dev/lmsasm/scanner"
	"github.com/ev3dev/lmsasm/token"
)

type Assembler struct {
	fs     *token.FileSet
	file   *ast.File
	errors scanner.ErrorList
}

func NewAssembler(fs *token.FileSet, file *ast.File) *Assembler {
	return &Assembler{fs: fs, file: file}
}

func resolveConstInt(expr ast.Expr) (value int32, err error) {
	switch e := expr.(type) {
	case *ast.BadExpr:
		err = errors.New("Bad expression")
	case *ast.BasicLit:
		switch e.Kind {
		case token.INT:
			var i int64
			i, err = strconv.ParseInt(e.Value, 0, 32)
			value = int32(i)
		default:
			err = errors.New("Expecting integer literal")
		}
	case *ast.Ident:
		if e.Obj == nil {
			err = errors.New("Unknown identifier in expression")
			return
		}
		switch e.Obj.Kind {
		case ast.Con:
			switch c := e.Obj.Data.(type) {
			case bytecodes.Define:
				switch v := c.Value.(type) {
				case int:
					value = int32(v)
				default:
					err = errors.New("Expecting integer identifier")
				}
			case bytecodes.EnumMember:
				value = c.Value
			case nil:
				if d, ok := e.Obj.Decl.(*ast.DefineSpec); ok {
					value, err = resolveConstInt(d.Value)
				} else {
					err = errors.New("Constant identifier is missing declaration")
				}
			default:
				err = errors.New("Unknown constant")
			}
		default:
			err = errors.New("Expecting constant identifier")
		}
	case *ast.ParenExpr:
		value, err = resolveConstInt(e.X)
	case *ast.BinaryExpr:
		var x, y int32
		x, err = resolveConstInt(e.X)
		if err != nil {
			return
		}
		y, err = resolveConstInt(e.Y)
		if err != nil {
			return
		}
		switch e.Op {
		case token.ADD:
			value = int32(x + y)
		case token.SUB:
			value = int32(x - y)
		case token.MUL:
			value = int32(x * y)
		case token.QUO:
			if y == 0 {
				err = errors.New("Division by zero")
				return
			}
			value = int32(x / y)
		default:
			err = errors.New("Unknown binary operator")
		}
	default:
		err = errors.New("Expecting constant expression")
	}

	return
}

func getValueSpecSize(spec *ast.ValueSpec) (size int32, err error) {
	switch spec.Type {
	case token.DATA8:
		size = 1
	case token.DATA16, token.HANDLE:
		size = 2
	case token.DATA32, token.DATAF:
		size = 4
	case token.ARRAY8, token.DATAS:
		size, err = resolveConstInt(spec.Length)
	case token.ARRAY16:
		size, err = resolveConstInt(spec.Length)
		if err == nil && size > math.MaxInt32/2 {
			err = errors.New("Array is too big")
		}
		size *= 2
	case token.ARRAY32, token.ARRAYF:
		size, err = resolveConstInt(spec.Length)
		if err == nil && size > math.MaxInt32/4 {
			err = errors.New("Array is too big")
		}
		size *= 4
	default:
		err = fmt.Errorf("Unknown value data type '%v'", spec.Type)
	}

	return
}

func getParamSpecSize(spec *ast.ParamSpec) (size int32, err error) {
	switch spec.Type {
	case token.IN_8, token.OUT_8, token.IO_8:
		size = 1
	case token.IN_16, token.OUT_16, token.IO_16, token.IN_H, token.OUT_H, token.IO_H:
		size = 2
	case token.IN_32, token.OUT_32, token.IO_32, token.IN_F, token.OUT_F, token.IO_F:
		size = 4
	case token.IN_S, token.OUT_S, token.IO_S:
		size, err = resolveConstInt(spec.Length)
	default:
		err = fmt.Errorf("Unknown parameter data type '%v'", spec.Type)
	}

	return
}

func align(val int32, size int32) int32 {
	a := int32(size)
	val += a - 1
	return a * (val / a)
}

// Flags for the first byte of each parameter. These are the same as the
// PRIMPAR_* macros in the LMS2012 source code.
const (
	primparShort     byte = 0x00
	primparLong      byte = 0x80
	primparConst     byte = 0x00
	primparVariable  byte = 0x40
	primparLocal     byte = 0x00
	primparGlobal    byte = 0x20
	primparHandle    byte = 0x10
	primparAddr      byte = 0x08
	primparIndex     byte = 0x1F
	primparConstSign byte = 0x20
	primparValue     byte = 0x3F
	primparBytes     byte = 0x07
	primparStringOld byte = 0
	primpar1Byte     byte = 1
	primpar2Bytes    byte = 2
	primpar4Bytes    byte = 3
	primparString    byte = 4
	primparLabel     byte = 0x20
)

func emitParamType(typ token.ParamType) *Instruction {
	var v uint8

	switch typ {
	case token.IN_8:
		v = 0x80
	case token.IN_16, token.IN_H:
		v = 0x81
	case token.IN_32:
		v = 0x82
	case token.IN_F:
		v = 0x83
	case token.IN_S:
		v = 0x84
	case token.OUT_8:
		v = 0x40
	case token.OUT_16, token.OUT_H:
		v = 0x41
	case token.OUT_32:
		v = 0x42
	case token.OUT_F:
		v = 0x43
	case token.OUT_S:
		v = 0x44
	case token.IO_8:
		v = 0xc0
	case token.IO_16, token.IO_H:
		v = 0xc1
	case token.IO_32:
		v = 0xc2
	case token.IO_F:
		v = 0xc3
	case token.IO_S:
		v = 0xc4
	default:
		panic("Unexpected token.ParamType")
	}

	return emitUint8(v, "param type")
}

func emitUint8(value uint8, desc string) *Instruction {
	return &Instruction{
		Bytes: []byte{value},
		size:  1,
		Desc:  desc,
	}
}

func lcBytes(flag byte, i int32) []byte {
	buf := new(bytes.Buffer)
	switch {
	case -32 < i && i < 32:
		buf.WriteByte(primparShort | flag | (byte(i) & primparValue))
	case -128 < i && i < 128:
		buf.WriteByte(primparLong | flag | primpar1Byte)
		buf.WriteByte(byte(i))
	case -32768 < i && i < 32768:
		buf.WriteByte(primparLong | flag | primpar2Bytes)
		binary.Write(buf, binary.LittleEndian, int16(i))
	default:
		buf.WriteByte(primparLong | flag | primpar4Bytes)
		binary.Write(buf, binary.LittleEndian, int32(i))
	}

	return buf.Bytes()
}

func emitIntConst(value, qualifier string, paramType bytecodes.ParamType, quirks QuirkFlags) (*Instruction, error) {
	i, err := strconv.ParseInt(value, 0, 32)
	b := lcBytes(primparConst, int32(i))
	if err != nil {
		// Allow unsigned int, but only for hex literals
		if strings.HasPrefix(value, "0x") {
			u, err := strconv.ParseUint(value, 0, 32)
			if err != nil {
				return nil, err
			}
			binary.LittleEndian.PutUint32(b[1:], uint32(u))
		} else {
			return nil, err
		}
	}

	switch paramType {
	case bytecodes.ParamTypeInt8, bytecodes.ParamTypeNumberParams:
		if b[0]&primparLong != 0 {
			if b[0]&primparBytes != primpar1Byte {
				return nil, fmt.Errorf("Integer value is too big for %v", paramType)
			}
		}
	case bytecodes.ParamTypeInt16:
		if b[0]&primparLong != 0 {
			if b[0]&primparBytes == primpar4Bytes {
				return nil, fmt.Errorf("Integer value is too big for %v", paramType)
			}
		}
	case bytecodes.ParamTypeInt32, bytecodes.ParamTypeVariable:
		// OK
	default:
		return nil, fmt.Errorf("Using int constant for non-integer parameter %v", paramType)
	}

	return &Instruction{
		Bytes: b,
		size:  int32(len(b)),
		Desc:  qualifier + " int",
	}, nil
}

func emitFloatConst(value, qualifier string, paramType bytecodes.ParamType, quirks QuirkFlags) (*Instruction, error) {
	f, err := strconv.ParseFloat(strings.TrimSuffix(value, "F"), 32)
	if err != nil {
		return nil, err
	}

	switch paramType {
	case bytecodes.ParamTypeFloat, bytecodes.ParamTypeVariable:
		// OK
	default:
		return nil, fmt.Errorf("Using float constant for non-float parameter %v", paramType)
	}

	var b []byte
	if quirks&OptimizeFloatConst != 0 {
		i := int32(math.Float32bits(float32(f)))
		b = lcBytes(primparConst, i)
	} else {
		// EV3-G quirk - 0.0F is always emitted as long value
		buf := new(bytes.Buffer)
		buf.WriteByte(primparLong | primparConst | primpar4Bytes)
		binary.Write(buf, binary.LittleEndian, float32(f))
		b = buf.Bytes()
	}

	return &Instruction{
		Bytes: b,
		size:  int32(len(b)),
		Desc:  qualifier + " float",
	}, nil
}

// unescaper replaces the escape sequences in string literals. All sequences are
// handled in a single pass so that the output of one replacement is never
// mistaken for part of another escape sequence.
var unescaper = strings.NewReplacer(
	`\\`, `\`,
	`\n`, "\n",
	`\r`, "\r",
	`\t`, "\t",
	// lms2012 uses `"` instead of `'` for \q, but this doesn't make
	// sense because strings are single quoted
	`\q`, "'",
)

func emitStringConst(value, qualifier string, paramType bytecodes.ParamType) (*Instruction, error) {
	switch paramType {
	case bytecodes.ParamTypeString, bytecodes.ParamTypeVariable:
		// OK
	case bytecodes.ParamTypeInt8:
		// TODO: ev3.yml needs to be updated to differentiate between PAR8 and array of PAR8
	default:
		return nil, fmt.Errorf("Using string constant for non-string parameter %v", paramType)
	}

	buf := new(bytes.Buffer)
	buf.WriteByte(byte(primparLong | primparConst | primparStringOld))
	buf.WriteString(unescaper.Replace(value))
	buf.WriteByte(0) // null terminator

	return &Instruction{
		Bytes: buf.Bytes(),
		size:  int32(buf.Len()),
		Desc:  qualifier + " string",
	}, nil
}

func emitEnum(value int32, paramType bytecodes.ParamType) (*Instruction, error) {
	b := lcBytes(primparConst, value)

	switch paramType {
	case bytecodes.ParamTypeInt8, bytecodes.ParamTypeNumberParams:
		if b[0]&primparLong != 0 {
			if b[0]&primparBytes != primpar1Byte {
				return nil, fmt.Errorf("Enum value is too big for %v", paramType)
			}
		}
	case bytecodes.ParamTypeInt16:
		if b[0]&primparLong != 0 {
			if b[0]&primparBytes == primpar4Bytes {
				return nil, fmt.Errorf("Enum value is too big for %v", paramType)
			}
		}
	case bytecodes.ParamTypeInt32, bytecodes.ParamTypeVariable:
		// OK
	default:
		return nil, fmt.Errorf("Using enum constant for non-integer parameter %v", paramType)
	}

	return &Instruction{
		Bytes: b,
		size:  int32(len(b)),
		Desc:  "enum",
	}, nil
}

func emitVar(variable variableInfo, global bool, paramType bytecodes.ParamType) (*Instruction, error) {
	if !valueTypeOk(variable.valueType, paramType) {
		return nil, fmt.Errorf("Variable type %v does not match parameter type %v",
			variable.valueType, paramType)
	}

	var flag byte
	var desc string
	if global {
		flag = primparGlobal
		desc = "global var"
	} else {
		flag = primparLocal
		desc = "local var"
	}
	b := lcBytes(primparVariable|flag, variable.offset)

	return &Instruction{
		Bytes: b,
		size:  int32(len(b)),
		Desc:  desc,
	}, nil
}

func emitHandle(variable variableInfo, global bool, paramType bytecodes.ParamType) (*Instruction, error) {
	if variable.valueType != token.HANDLE {
		// TODO: additional type checking could be done to ensure this is an array
		// handle vs. a file handle
		return nil, errors.New("Expecting HANDLE variable")
	}

	switch paramType {
	case bytecodes.ParamTypeString, bytecodes.ParamTypeVariable:
		// OK
	case bytecodes.ParamTypeInt8, bytecodes.ParamTypeInt16, bytecodes.ParamTypeInt32, bytecodes.ParamTypeFloat:
		// TODO: ev3.yml needs to be updated to differentiate between PAR8 and array of PAR8
	default:
		return nil, fmt.Errorf("Cannot use handle for parameter %v", paramType)
	}

	flags := byte(primparLong | primparVariable | primparHandle)
	var desc string
	if global {
		flags |= primparGlobal
		desc = "global"
	} else {
		flags |= primparLocal
		desc = "local"
	}

	buf := new(bytes.Buffer)
	if -128 < variable.offset && variable.offset < 128 {
		buf.WriteByte(flags | primpar1Byte)
		buf.WriteByte(byte(variable.offset))
	} else {
		buf.WriteByte(flags | primpar2Bytes)
		binary.Write(buf, binary.LittleEndian, int16(variable.offset))
	}

	return &Instruction{
		Bytes: buf.Bytes(),
		size:  int32(buf.Len()),
		Desc:  desc + " handle",
	}, nil
}

func emitObjCall(obj *ast.ObjDecl) *Instruction {
	buf := new(bytes.Buffer)
	buf.Write(lcBytes(primparConst, obj.Index+1))
	if obj.Tok == token.SUBCALL {
		buf.WriteByte(obj.ParamCount)
	}

	return &Instruction{
		Bytes: buf.Bytes(),
		size:  int32(buf.Len()),
		Desc:  "object call",
	}
}

func emitExpr(expr ast.Expr, paramType bytecodes.ParamType, direction bytecodes.Direction,
	globals, locals map[string]variableInfo, quirks QuirkFlags) (inst *Instruction, err error) {
	switch e := expr.(type) {
	case *ast.BadExpr:
		err = errors.New("Bad expression")
		return
	case *ast.Ident:
		if e.Obj == nil {
			err = errors.New("Unknown identifier in expression")
			return
		}
		switch e.Obj.Kind {
		case ast.Bad:
			err = errors.New("Bad identifier")
		case ast.Con:
			if direction != bytecodes.DirectionIn {
				err = errors.New("Cannot use constant as argument to out parameter")
				return
			}
			switch c := e.Obj.Data.(type) {
			case bytecodes.Define:
				switch v := c.Value.(type) {
				case int:
					inst, err = emitIntConst(strconv.Itoa(v), "define", paramType, quirks)
				case float64:
					inst, err = emitFloatConst(strconv.FormatFloat(v, 'f', -1, 32), "define", paramType, quirks)
				case string:
					inst, err = emitStringConst(v, "define", paramType)
				default:
					err = errors.New("Unknown type in bytecode defines")
				}
			case bytecodes.EnumMember:
				inst, err = emitEnum(c.Value, paramType)
			case nil:
				d := e.Obj.Decl.(*ast.DefineSpec)
				inst, err = emitExpr(d.Value, paramType, direction, globals, locals, quirks)
			default:
				err = errors.New("Unknown constant")
			}
		case ast.Obj:
			o := e.Obj.Decl.(*ast.ObjDecl)
			inst = emitObjCall(o)
		case ast.Var:
			info, ok := locals[e.Name]
			global := false
			if !ok {
				info, ok = globals[e.Name]
				global = true
			}
			if ok {
				inst, err = emitVar(info, global, paramType)
			} else {
				err = errors.New("Unknown variable")
			}
		case ast.Par:
			if info, ok := locals[e.Name]; ok {
				inst, err = emitVar(info, false, paramType)
			} else {
				err = errors.New("Unknown parameter")
			}
		case ast.Op:
			err = errors.New("Opcode not allowed as argument")
		case ast.Cmd:
			cmd := e.Obj.Data.(bytecodes.Command)
			inst, err = emitIntConst(strconv.Itoa(int(cmd.Value)), "subcommand", bytecodes.ParamTypeInt8, quirks)
		case ast.Lbl:
			// label bytes will be filled in later
			inst = &Instruction{size: 3, Desc: "label", label: e}
		}
	case *ast.BasicLit:
		if direction != bytecodes.DirectionIn {
			err = errors.New("Using literal on out parameter")
			return
		}
		switch e.Kind {
		case token.INT:
			inst, err = emitIntConst(e.Value, "literal", paramType, quirks)
		case token.FLOAT:
			inst, err = emitFloatConst(e.Value, "literal", paramType, quirks)
		case token.STRING:
			// e.Value is quoted, so slice to trim the quotes
			inst, err = emitStringConst(e.Value[1:len(e.Value)-1], "literal", paramType)
		default:
			err = errors.New("Bad literal")
		}
	case *ast.ParenExpr:
		inst, err = emitExpr(e.X, paramType, direction, globals, locals, quirks)
	case *ast.UnaryExpr:
		switch e.Op {
		case token.AT:
			if ident, ok := e.X.(*ast.Ident); ok {
				info, ok := locals[ident.Name]
				global := false
				if !ok {
					info, ok = globals[ident.Name]
					global = true
				}
				if ok {
					inst, err = emitHandle(info, global, paramType)
				} else {
					err = errors.New("Unknown handle")
				}
			} else {
				err = errors.New("Expecting identifier")
			}
		case token.BANG:
			// bang operator lets us pass anything as a parameter - unsafe!
			inst, err = emitExpr(e.X, bytecodes.ParamTypeVariable, bytecodes.DirectionIn, globals, locals, quirks)
		case token.ADD:
			inst, err = emitExpr(e.X, paramType, direction, globals, locals, quirks)
		case token.SUB:
			if lit, ok := e.X.(*ast.BasicLit); ok {
				switch lit.Kind {
				case token.INT:
					inst, err = emitIntConst("-"+lit.Value, "literal", paramType, quirks)
				case token.FLOAT:
					inst, err = emitFloatConst("-"+lit.Value, "literal", paramType, quirks)
				case token.STRING:
					err = errors.New("Expecting numeric literal")
				}
			} else {
				err = errors.New("Expecting literal")
			}
		default:
			err = errors.New("Unknown unary operator")
		}
	case *ast.BinaryExpr:
		// TODO: should handle types other than int
		var i int32
		if i, err = resolveConstInt(e); err == nil {
			inst, err = emitIntConst(strconv.Itoa(int(i)), "sum", paramType, quirks)
		}
	}

	return
}

type Program struct {
	Magic      [4]byte
	Size       int32
	Version    uint16
	GlobalSize int32
	Objects    []*Object
}

type Object struct {
	Offset       int32
	Owner        uint16
	Trigger      int16
	LocalSize    int32
	Instructions []*Instruction
}

type Instruction struct {
	Bytes []byte
	size  int32
	Desc  string // for debug
	label *ast.Ident
}

// QuirkFlags change the compiler behavior
type QuirkFlags uint32

// QuirkFlags values
const (
	OptimizeFloatConst       QuirkFlags = 1 << iota // allow float constant values to be smaller than primparLong | primparConst | primpar4Bytes
	OptimizeLabels                                  // allow labels offset constant values to be smaller than primparLong | primparConst | primpar2Bytes
	OptimizeDuplicateObjects                        // allow multiple object pointer to point to the same bytecodes
)

// AssembleOptions specify options for the Assemble() function
type AssembleOptions struct {
	Version uint16
	Quirks  QuirkFlags
}

// OptimizeLabels reduces the size of offsets to labels to the optimum size
// instead of using the default size of 3 bytes. The return value is the total
// size in which the list of instructions has changed.
func optimizeLabels(instructions []*Instruction, labels map[string]int32, baseOffset int32) int32 {
	totalDiff := int32(0)
	ipc := baseOffset
	for _, i := range instructions {
		if i.label != nil {
			if offset, ok := labels[i.label.Name]; ok {
				// see what the actual size of the label is
				bytes := lcBytes(primparConst, offset-ipc-i.size)
				diff := i.size - int32(len(bytes))
				// if the size of the label changed from the previous value then
				// update the size of this instruction and the offset of all labels
				// after this instruction
				if diff > 0 {
					totalDiff += diff
					i.size -= diff
					for n, l := range labels {
						if l > ipc {
							labels[n] -= diff
						}
					}
				}
			}
		}
		ipc += i.size
	}
	return totalDiff
}

func tokenParamTypeToBytecodeParamType(paramType token.ParamType) (bytecodes.ParamType, bytecodes.Direction) {
	switch paramType {
	case token.IN_8:
		return bytecodes.ParamTypeInt8, bytecodes.DirectionIn
	case token.IN_16:
		return bytecodes.ParamTypeInt16, bytecodes.DirectionIn
	case token.IN_32:
		return bytecodes.ParamTypeInt32, bytecodes.DirectionIn
	case token.IN_F:
		return bytecodes.ParamTypeFloat, bytecodes.DirectionIn
	case token.IN_S:
		return bytecodes.ParamTypeString, bytecodes.DirectionIn
	case token.IN_H:
		return bytecodes.ParamTypeHandle, bytecodes.DirectionIn
	case token.OUT_8:
		return bytecodes.ParamTypeInt8, bytecodes.DirectionOut
	case token.OUT_16:
		return bytecodes.ParamTypeInt16, bytecodes.DirectionOut
	case token.OUT_32:
		return bytecodes.ParamTypeInt32, bytecodes.DirectionOut
	case token.OUT_F:
		return bytecodes.ParamTypeFloat, bytecodes.DirectionOut
	case token.OUT_S:
		return bytecodes.ParamTypeString, bytecodes.DirectionOut
	case token.OUT_H:
		return bytecodes.ParamTypeHandle, bytecodes.DirectionOut
	case token.IO_8:
		return bytecodes.ParamTypeInt8, bytecodes.DirectionInOut
	case token.IO_16:
		return bytecodes.ParamTypeInt16, bytecodes.DirectionInOut
	case token.IO_32:
		return bytecodes.ParamTypeInt32, bytecodes.DirectionInOut
	case token.IO_F:
		return bytecodes.ParamTypeFloat, bytecodes.DirectionInOut
	case token.IO_S:
		return bytecodes.ParamTypeString, bytecodes.DirectionInOut
	case token.IO_H:
		return bytecodes.ParamTypeHandle, bytecodes.DirectionInOut
	}
	panic("Bad token.ParamType")
}

func valueTypeOk(valueType token.ValueType, paramType bytecodes.ParamType) bool {
	switch valueType {
	case token.DATA8, token.ARRAY8:
		return paramType == bytecodes.ParamTypeInt8 || paramType == bytecodes.ParamTypeVariable
	case token.DATA16, token.ARRAY16:
		return paramType == bytecodes.ParamTypeInt16 || paramType == bytecodes.ParamTypeVariable
	case token.DATA32, token.ARRAY32:
		return paramType == bytecodes.ParamTypeInt32 || paramType == bytecodes.ParamTypeVariable
	case token.DATAF, token.ARRAYF:
		return paramType == bytecodes.ParamTypeFloat || paramType == bytecodes.ParamTypeVariable
	case token.DATAS:
		return paramType == bytecodes.ParamTypeString || paramType == bytecodes.ParamTypeInt8 || paramType == bytecodes.ParamTypeVariable
	case token.HANDLE:
		return paramType == bytecodes.ParamTypeHandle || paramType == bytecodes.ParamTypeVariable
	}
	panic("Bad token.ValueType")
}

func tokenParamTypeToTokenValueType(paramType token.ParamType) token.ValueType {
	switch paramType {
	case token.IN_8, token.OUT_8, token.IO_8:
		return token.DATA8
	case token.IN_16, token.OUT_16, token.IO_16:
		return token.DATA16
	case token.IN_32, token.OUT_32, token.IO_32:
		return token.DATA32
	case token.IN_F, token.OUT_F, token.IO_F:
		return token.DATAF
	case token.IN_S, token.OUT_S, token.IO_S:
		return token.DATAS
	case token.IN_H, token.OUT_H, token.IO_H:
		return token.HANDLE
	}
	panic("Bad token.ParamType")
}

func paramTypes(file *ast.File, expr ast.Expr) ([]token.ParamType, error) {
	arg, ok := expr.(*ast.Ident)
	if !ok {
		return nil, errors.New("First argument must be the name of a subcall")
	}
	for _, decl := range file.Decls {
		if objDecl, ok := decl.(*ast.ObjDecl); ok && objDecl.Name.Name == arg.Name {
			paramTypes := make([]token.ParamType, 0, objDecl.ParamCount)
			for _, stmt := range objDecl.Body {
				if x, ok := stmt.(*ast.DeclStmt); ok {
					if y, ok := x.Decl.(*ast.GenDecl); ok && y.Tok == token.PARAMTYPE {
						paramTypes = append(paramTypes, y.Spec.(*ast.ParamSpec).Type)
					}
				}
			}
			if len(paramTypes) != int(objDecl.ParamCount) {
				return nil, errors.New("Too many parameters")
			}
			return paramTypes, nil
		}
	}
	return nil, errors.New("Missing parameters")
}

// endsWithCall tests if the last statement in body is a call to op. A label after
// the call counts as a statement since the label can be the target of a jump.
func endsWithCall(body []ast.Stmt, op *ast.Object) bool {
	if len(body) == 0 {
		return false
	}
	stmt := body[len(body)-1]
	for {
		labeled, ok := stmt.(*ast.LabeledStmt)
		if !ok {
			break
		}
		stmt = labeled.Stmt
	}
	call, ok := stmt.(*ast.CallStmt)
	return ok && call.Op.Obj == op
}

// checkDefines reports an error for each define in file that directly or
// indirectly refers to itself. These can never be resolved to a value.
func (a *Assembler) checkDefines() {
	const (
		visiting = iota + 1
		done
	)
	state := make(map[*ast.DefineSpec]int)

	var visit func(spec *ast.DefineSpec)
	visit = func(spec *ast.DefineSpec) {
		state[spec] = visiting
		ast.Inspect(spec.Value, func(node ast.Node) bool {
			ident, ok := node.(*ast.Ident)
			if !ok || ident.Obj == nil {
				return true
			}
			if ref, ok := ident.Obj.Decl.(*ast.DefineSpec); ok {
				switch state[ref] {
				case visiting:
					a.errors.Add(a.fs.Position(ident.Pos()), fmt.Sprintf("Define %s refers to itself", ref.Name.Name))
				case done:
					// OK
				default:
					visit(ref)
				}
			}
			return true
		})
		state[spec] = done
	}

	// Only defines in the global scope can be used before they are declared, so
	// there is no need to check defines inside of objects.
	for _, decl := range a.file.Decls {
		if d, ok := decl.(*ast.GenDecl); ok {
			if spec, ok := d.Spec.(*ast.DefineSpec); ok && state[spec] == 0 {
				visit(spec)
			}
		}
	}
}

type variableInfo struct {
	offset    int32
	valueType token.ValueType
}

// Assemble compiles code into LMS2012 VM bytecodes
func (a *Assembler) Assemble(options *AssembleOptions) (Program, error) {
	a.checkDefines()
	if err := a.errors.Err(); err != nil {
		return Program{}, err
	}

	var nextGlobal int32
	var objects []*Object
	globals := make(map[string]variableInfo)

	var headerSize int32 = 16 // size of program header
	for _, decl := range a.file.Decls {
		if _, ok := decl.(*ast.ObjDecl); ok {
			headerSize += 12 // size of object header
		}
	}
	// program counter starts after headers
	pc := headerSize

	for _, decl := range a.file.Decls {
		switch d := decl.(type) {
		case *ast.BadDecl:
			a.errors.Add(a.fs.Position(d.Pos()), "Bad declaration")
		case *ast.GenDecl:
			switch s := d.Spec.(type) {
			case *ast.ValueSpec:
				size, err := getValueSpecSize(s)
				if err != nil {
					a.errors.Add(a.fs.Position(s.Length.Pos()), err.Error())
					continue
				}
				if size == 2 || size == 4 {
					nextGlobal = align(nextGlobal, size)
				}
				globals[s.Name.Name] = variableInfo{nextGlobal, s.Type}
				nextGlobal += int32(size)
			case *ast.ParamSpec:
				a.errors.Add(a.fs.Position(d.Pos()), "Parameter declaration in global scope")
			}
		case *ast.ObjDecl:
			offset := pc
			var owner uint16
			var trigger int16
			var nextLocal int32
			var instructions []*Instruction
			locals := make(map[string]variableInfo)
			labels := make(map[string]int32)

			if d.Tok == token.BLOCK {
				trigger = 1
				owner = 1
			}

			if d.Tok == token.SUBCALL {
				trigger = 1
				i := emitUint8(d.ParamCount, "param count")
				pc += i.size
				instructions = append(instructions, i)
			}

			for _, stmt := range d.Body {
			start:
				switch s := stmt.(type) {
				case *ast.BadStmt:
					a.errors.Add(a.fs.Position(s.Pos()), "Bad statement")
				case *ast.DeclStmt:
					switch d2 := s.Decl.(type) {
					case *ast.BadDecl:
						a.errors.Add(a.fs.Position(d2.Pos()), "Bad declaration")
					case *ast.GenDecl:
						switch s := d2.Spec.(type) {
						case *ast.ValueSpec:
							size, err := getValueSpecSize(s)
							if err != nil {
								a.errors.Add(a.fs.Position(s.Pos()), err.Error())
								continue
							}
							if size == 2 || size == 4 {
								nextLocal = align(nextLocal, size)
							}
							locals[s.Name.Name] = variableInfo{nextLocal, s.Type}
							nextLocal += int32(size)
						case *ast.ParamSpec:
							// TODO: should check that parameters are not declared
							// after the first ObjDecl (and probably before the
							// first ValueSpce too)
							size, err := getParamSpecSize(s)
							if err != nil {
								a.errors.Add(a.fs.Position(s.Pos()), err.Error())
								continue
							}
							if size == 2 || size == 4 {
								nextLocal = align(nextLocal, size)
							}
							locals[s.Name.Name] = variableInfo{nextLocal, tokenParamTypeToTokenValueType(s.Type)}
							nextLocal += int32(size)
							i := emitParamType(s.Type)
							pc += i.size
							instructions = append(instructions, i)
							switch s.Type {
							case token.IN_S, token.OUT_S, token.IO_S:
								if size, err := resolveConstInt(s.Length); err == nil {
									// TODO: should probably check size here to make sure
									// we are not overflowing uint8
									i := emitUint8(uint8(size), "param size")
									pc += i.size
									instructions = append(instructions, i)
								} else {
									a.errors.Add(a.fs.Position(s.Length.Pos()), err.Error())
								}
							}
						}
					case *ast.ObjDecl:
						a.errors.Add(a.fs.Position(d2.Pos()), "Nested object declaration not allowed")
					}
				case *ast.LabeledStmt:
					labels[s.Label.Name] = pc
					stmt = s.Stmt
					// continue for-loop, but use nested stmt instead of next range d.Body
					goto start
				case *ast.CallStmt:
					x := s.Op.Obj
					if x == nil {
						a.errors.Add(a.fs.Position(s.Op.Pos()), "Unknown opcode")
					} else if x.Kind == ast.Op {
						opcode := x.Data.(bytecodes.Opcode)
						i := emitUint8(opcode.Value, "opcode")
						pc += i.size
						instructions = append(instructions, i)
						expectedNumArgs := len(opcode.Params)
						if expectedNumArgs == 0 && len(s.Args) > 0 {
							a.errors.Add(a.fs.Position(s.Op.Pos()), fmt.Sprintf("Expecting %v arguments but have %v",
								expectedNumArgs, len(s.Args)))
							continue
						}
						for n, arg := range s.Args {
							// These are the "anything goes" settings, so assume that by default
							// Then try to figure out what the parameter type really is
							var paramType bytecodes.ParamType = bytecodes.ParamTypeVariable
							var direction = bytecodes.DirectionIn

							// FIXME: look up CALL opcode instead of using 0x09
							if opcode.Value == 0x09 {
								if n == 0 {
									// TODO: could do further verification that this is a handle to a valid subcall
									paramType = opcode.Params[n].Type
									direction = opcode.Params[n].Dir
									expectedNumArgs = 1
									if types, err := paramTypes(a.file, arg); err == nil {
										expectedNumArgs = len(types) + 1
									}
								} else {
									// If this is a CALL(), then lookup parameter types from the subcall object
									paramTypes, err := paramTypes(a.file, s.Args[0])
									if err == nil {
										expectedNumArgs = len(paramTypes) + 1
										// if n is out of range, error will be handled later by expectedNumArgs
										if n <= len(paramTypes) {
											paramType, direction = tokenParamTypeToBytecodeParamType(paramTypes[n-1])
										}
									} else {
										a.errors.Add(a.fs.Position(arg.Pos()), err.Error())
									}
								}
							} else if n > 0 && opcode.Params[0].Type == bytecodes.ParamTypeSubparam {
								// If this is an opcode with a subcommand, then lookup the parameter
								// types in the subcommand
								if ident, ok := s.Args[0].(*ast.Ident); ok {
									for subp, cmd := range opcode.Params[0].Commands {
										if subp == ident.Name {
											if n <= len(cmd.Params) {
												paramType = cmd.Params[n-1].Type
												direction = cmd.Params[n-1].Dir
											}
											break
										}
									}
								}
								// No match case is handled below and will result in compiler error
								// so it is safe to ignore it here.
							} else if n < len(opcode.Params) {
								paramType = opcode.Params[n].Type
								direction = opcode.Params[n].Dir

								// if the parameter is a subcommand, validate it
								if paramType == bytecodes.ParamTypeSubparam {
									match := false
									if ident, ok := arg.(*ast.Ident); ok {
										for subp, subcmd := range opcode.Params[n].Commands {
											if subp == ident.Name {
												expectedNumArgs = len(subcmd.Params) + 1
												match = true
												break
											}
										}
									}
									if !match {
										a.errors.Add(a.fs.Position(arg.Pos()), fmt.Sprintf("Bad subparameter for opcode %s", x.Name))
									}
								}
							}

							// check the last parameter to see if it is PARVALUES
							lastParamIndex := len(opcode.Params) - 1
							lastParam := opcode.Params[lastParamIndex]
							if opcode.Params[0].Type == bytecodes.ParamTypeSubparam {
								// If this is an opcode with a subcommand, then lookup the parameter
								// types in the subcommand
								if ident, ok := s.Args[0].(*ast.Ident); ok {
									for subp, cmd := range opcode.Params[0].Commands {
										if subp == ident.Name && len(cmd.Params) > 0 {
											lastParamIndex = len(cmd.Params)
											lastParam = cmd.Params[lastParamIndex-1]
											break
										}
									}
								}
							}
							if paramType == bytecodes.ParamTypeValues || (n > lastParamIndex && lastParam.Type == bytecodes.ParamTypeValues) {
								paramType = lastParam.ElementType
								direction = lastParam.Dir
							}

							// making the assumption that PARVALUES is always preceded by a length argument
							if n == lastParamIndex-1 && lastParam.Type == bytecodes.ParamTypeValues {
								if value, err := resolveConstInt(arg); err == nil {
									expectedNumArgs += int(value) - 1
								} else {
									a.errors.Add(a.fs.Position(arg.Pos()), err.Error())
								}
							}

							if paramType == bytecodes.ParamTypeNumberParams {
								if value, err := resolveConstInt(arg); err == nil {
									expectedNumArgs += int(value)
								} else {
									a.errors.Add(a.fs.Position(arg.Pos()), err.Error())
								}
							}

							i, err := emitExpr(arg, paramType, direction, globals, locals, options.Quirks)
							if err == nil {
								pc += i.size
								instructions = append(instructions, i)
							} else {
								a.errors.Add(a.fs.Position(arg.Pos()), err.Error())
							}
						}
						if expectedNumArgs != len(s.Args) {
							a.errors.Add(a.fs.Position(s.Op.Pos()), fmt.Sprintf("Expecting %v arguments but have %v",
								expectedNumArgs, len(s.Args)))
						}
					} else {
						a.errors.Add(a.fs.Position(s.Op.Pos()), "Expecting opcode")
					}
				}
			}

			// subcalls have an implicit RETURN() op at the end

			if d.Tok == token.SUBCALL {
				if x, ok := a.file.Scope.Outer.Objects["RETURN"]; ok {
					// skip implicit return if last statement is RETURN
					if !endsWithCall(d.Body, x) {
						i := emitUint8(x.Data.(bytecodes.Opcode).Value, "return")
						pc += i.size
						instructions = append(instructions, i)
					}
				} else {
					// TODO: would be better to add RBrace token to ast.ObjDecl
					// and use it's pos here.
					a.errors.Add(a.fs.Position(d.Pos()), "Missing 'RETURN' in bytecodes")
				}
			}

			// each object has an implicit OBJECT_END() op at the end

			if x, ok := a.file.Scope.Outer.Objects["OBJECT_END"]; ok {
				i := emitUint8(x.Data.(bytecodes.Opcode).Value, "object end")
				pc += i.size
				instructions = append(instructions, i)
			} else {
				// TODO: would be better to add RBrace token to ast.ObjDecl
				// and use it's pos here.
				a.errors.Add(a.fs.Position(d.Pos()), "Missing 'OBJECT_END' in bytecodes")
			}

			// resolve the labels

			// The EV3-G desktop software optimizes the size of labels
			if options.Quirks&OptimizeLabels != 0 {
				for {
					diff := optimizeLabels(instructions, labels, offset)
					if diff == 0 {
						break
					}
					pc -= diff
				}
			}

			ipc := offset
			for _, i := range instructions {
				if i.label != nil {
					if offset, ok := labels[i.label.Name]; ok {
						if options.Quirks&OptimizeLabels != 0 {
							i.Bytes = lcBytes(primparConst, int32(offset-ipc-i.size))
						} else {
							// all labels need to be 3 bytes in size
							buf := new(bytes.Buffer)
							buf.WriteByte(primparLong | primpar2Bytes)
							binary.Write(buf, binary.LittleEndian, int16(offset-ipc-3))
							i.Bytes = buf.Bytes()
						}
					} else {
						a.errors.Add(a.fs.Position(i.label.Pos()), "Could not find matching label")
					}
					i.label = nil
				}
				ipc += i.size
			}

			o := &Object{
				Offset:       offset,
				Owner:        owner,
				Trigger:      trigger,
				LocalSize:    nextLocal,
				Instructions: instructions,
			}

			if options.Quirks&OptimizeDuplicateObjects != 0 {
				for _, o2 := range objects {
					if o.Owner != o2.Owner {
						continue
					}
					if o.Trigger != o2.Trigger {
						continue
					}
					if o.LocalSize != o2.LocalSize {
						continue
					}
					instEqual := func() bool {
						if len(o.Instructions) != len(o2.Instructions) {
							return false
						}
						for i := range o.Instructions {
							if !bytes.Equal(o.Instructions[i].Bytes, o2.Instructions[i].Bytes) {
								return false
							}
						}
						return true
					}
					if !instEqual() {
						continue
					}
					// objects are equal, so make new object point to offset of
					// old object
					o.Offset = o2.Offset
					o.Instructions = nil
					pc = offset
					break
				}
			}

			objects = append(objects, o)
		}
	}
	p := Program{
		Magic:      [4]byte{'L', 'E', 'G', 'O'},
		Size:       pc,
		Version:    options.Version,
		GlobalSize: nextGlobal,
		Objects:    objects,
	}

	return p, a.errors.Err()
}

func (p *Program) Write(w io.Writer) error {
	// program header

	_, err := w.Write(p.Magic[:])
	if err != nil {
		return err
	}

	err = binary.Write(w, binary.LittleEndian, p.Size)
	if err != nil {
		return err
	}

	err = binary.Write(w, binary.LittleEndian, p.Version)
	if err != nil {
		return err
	}

	err = binary.Write(w, binary.LittleEndian, int16(len(p.Objects)))
	if err != nil {
		return err
	}

	err = binary.Write(w, binary.LittleEndian, p.GlobalSize)
	if err != nil {
		return err
	}

	// object headers

	for _, o := range p.Objects {
		err = binary.Write(w, binary.LittleEndian, o.Offset)
		if err != nil {
			return err
		}

		err = binary.Write(w, binary.LittleEndian, o.Owner)
		if err != nil {
			return err
		}

		err = binary.Write(w, binary.LittleEndian, o.Trigger)
		if err != nil {
			return err
		}

		err = binary.Write(w, binary.LittleEndian, o.LocalSize)
		if err != nil {
			return err
		}
	}

	// objects

	for _, o := range p.Objects {
		for _, i := range o.Instructions {
			_, err = w.Write(i.Bytes)
			if err != nil {
				return err
			}
		}
	}

	return nil
}
