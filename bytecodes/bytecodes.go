// Copyright 2016 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

// Package bytecodes provides definitions of the bytecodes of the LMS2012 VM.
package bytecodes

import (
	"embed"
	"fmt"

	"go.yaml.in/yaml/v3"

	"github.com/ev3dev/lmsasm/ast"
)

//go:embed data/*.yml
var data embed.FS

// Defs contains all of the definitions for a specific VM.
type Defs struct {
	Defines map[string]Define
	Enums   map[string]Enum
	Ops     map[string]Opcode
}

// Opcode defines a VM opcode.
type Opcode struct {
	Desc    string `yaml:",omitempty"`
	Value   uint8
	Params  []Param
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

// Param defines a parameter of an opcode or subcommand.
type Param struct {
	Name        string
	Desc        string `yaml:",omitempty"`
	Type        ParamType
	ElementType ParamType `yaml:"element-type,omitempty"`
	Dir         Direction
	Commands    map[string]Command `yaml:",omitempty"`
	Enum        *Enum              `yaml:",omitempty"`
	Remarks     string             `yaml:",omitempty"`
}

// ParamType is the type of a parameter.
type ParamType string

const (
	ParamTypeSubparam     ParamType = "SUBP"
	ParamTypeNumberParams ParamType = "PARNO"
	ParamTypeLabel        ParamType = "PARLAB"
	ParamTypeValues       ParamType = "PARVALUES"
	ParamTypeInt8         ParamType = "PAR8"
	ParamTypeInt16        ParamType = "PAR16"
	ParamTypeInt32        ParamType = "PAR32"
	ParamTypeFloat        ParamType = "PARF"
	ParamTypeString       ParamType = "PARS"
	ParamTypeVariable     ParamType = "PARV"
	ParamTypeHandle       ParamType = "PARH"
)

// Direction specifies if a parameter is an input, an output or both.
type Direction string

const (
	DirectionIn    Direction = "in"
	DirectionOut   Direction = "out"
	DirectionInOut Direction = "inout"
)

// SupportType is the name of a VM implementation.
type SupportType string

const (
	SupportTypeOfficial SupportType = "official"
	SupportTypeXtended  SupportType = "xtended"
	SupportTypeCompat   SupportType = "compat"
)

// Command defines a subcommand of an opcode.
type Command struct {
	Desc    string `yaml:",omitempty"`
	Value   uint8
	Params  []Param
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

// Enum defines a group of related constants.
type Enum struct {
	Desc    string `yaml:",omitempty"`
	Members map[string]EnumMember
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

// EnumMember defines a constant in an Enum.
type EnumMember struct {
	Desc    string `yaml:",omitempty"`
	Value   int32
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

// Define defines a constant.
type Define struct {
	Desc    string `yaml:",omitempty"`
	Value   any
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

// Support specifies which VM implementations support a definition.
type Support struct {
	Official bool
	Xtended  bool
	Compat   bool
}

// OpcodeLookup returns a map of values to names of the supported opcodes.
func (s SupportType) OpcodeLookup(ops map[string]Opcode) map[uint8]string {
	m := make(map[uint8]string)
	for k, v := range ops {
		if !v.Support.Check(s) {
			continue
		}
		m[v.Value] = k
	}
	return m
}

// CommandLookup returns a map of values to names of the supported subcommands.
func (s SupportType) CommandLookup(cmds map[string]Command) map[uint8]string {
	m := make(map[uint8]string)
	for k, v := range cmds {
		if !v.Support.Check(s) {
			continue
		}
		m[v.Value] = k
	}
	return m
}

// EnumLookup returns a map of values to names of the supported enum members.
func (s SupportType) EnumLookup(ems map[string]EnumMember) map[int32]string {
	m := make(map[int32]string)
	for k, v := range ems {
		if !v.Support.Check(s) {
			continue
		}
		m[v.Value] = k
	}
	return m
}

// Check tests if v is supported.
func (s *Support) Check(v SupportType) bool {
	if s == nil {
		return true // default value when "support:" is not specified in yaml
	}
	switch v {
	case SupportTypeOfficial:
		return s.Official
	case SupportTypeXtended:
		return s.Xtended
	case SupportTypeCompat:
		return s.Compat
	default:
		panic(fmt.Sprintf("bad support version name %v", v))
	}
}

// Load returns the definitions with the given name, e.g. "ev3".
func Load(name string) (Defs, error) {
	text, err := data.ReadFile("data/" + name + ".yml")
	if err != nil {
		return Defs{}, err
	}

	var defs Defs
	if err := yaml.Unmarshal(text, &defs); err != nil {
		return Defs{}, err
	}
	return defs, nil
}

// Scope returns a scope containing all of the supported names from the definitions
// with the given name.
func Scope(name string, support SupportType) (*ast.Scope, error) {
	switch support {
	case SupportTypeOfficial, SupportTypeXtended, SupportTypeCompat:
		// OK
	default:
		return nil, fmt.Errorf("unknown support type %q, expecting %q, %q or %q", support,
			SupportTypeOfficial, SupportTypeXtended, SupportTypeCompat)
	}

	defs, err := Load(name)
	if err != nil {
		return nil, err
	}

	s := ast.NewScope(nil)

	for k, v := range defs.Defines {
		if !v.Support.Check(support) {
			continue
		}
		o := ast.NewObj(ast.Con, k)
		o.Decl = s
		o.Data = v
		s.Insert(o)
	}

	for _, e := range defs.Enums {
		for k, v := range e.Members {
			if !v.Support.Check(support) {
				continue
			}
			o := ast.NewObj(ast.Con, k)
			o.Decl = s
			o.Data = v
			s.Insert(o)
		}
	}

	for k, v := range defs.Ops {
		if !v.Support.Check(support) {
			continue
		}
		o := ast.NewObj(ast.Op, k)
		o.Decl = s
		o.Data = v
		s.Insert(o)
		for _, p := range v.Params {
			for k, v := range p.Commands {
				if !v.Support.Check(support) {
					continue
				}
				o := ast.NewObj(ast.Cmd, k)
				o.Decl = s
				o.Data = v
				s.Insert(o)
			}
		}
	}

	return s, nil
}
