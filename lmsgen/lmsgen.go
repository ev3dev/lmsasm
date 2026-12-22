// Copyright 2016 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package main

import (
	"flag"
	"io"
	"log"
	"os"
	"text/template"

	"github.com/ev3dev/lmsasm/bytecodes"
)

func opLookup(d bytecodes.Defs, s bytecodes.SupportType) map[uint8]string {
	return s.OpcodeLookup(d.Ops)
}

func cmdLookup(p bytecodes.Param, s bytecodes.SupportType) map[uint8]string {
	return s.CommandLookup(p.Commands)
}

func enumLookup(e bytecodes.Enum, s bytecodes.SupportType) map[int32]string {
	return s.EnumLookup(e.Members)
}

func isString(value any) bool {
	_, ok := value.(string)
	return ok
}

func official() bytecodes.SupportType {
	return bytecodes.SupportTypeOfficial
}

func xtended() bytecodes.SupportType {
	return bytecodes.SupportTypeXtended
}

func compat() bytecodes.SupportType {
	return bytecodes.SupportTypeCompat
}

func main() {
	in := flag.String("in", "-", `The input template file. "-" is STDIN.`)
	out := flag.String("out", "-", `The generated output file. "-" is STDOUT.`)
	flag.Parse()

	var text []byte
	var err error
	if *in == "-" {
		text, err = io.ReadAll(os.Stdin)
	} else {
		text, err = os.ReadFile(*in)
	}
	if err != nil {
		log.Fatalln("Failed to read input:", err)
	}

	funcs := template.FuncMap{
		"opLookup":   opLookup,
		"cmdLookup":  cmdLookup,
		"enumLookup": enumLookup,
		"isString":   isString,
		"official":   official,
		"xtended":    xtended,
		"compat":     compat,
	}

	defs, err := bytecodes.Load("ev3")
	if err != nil {
		log.Fatalln("Error reading bytecodes:", err)
	}
	tmpl, err := template.New(*in).Funcs(funcs).Parse(string(text))
	if err != nil {
		log.Fatalln("Error parsing template:", err)
	}

	outFile := os.Stdout
	if *out != "-" {
		outFile, err = os.Create(*out)
		if err != nil {
			log.Fatalln("Could not create output file:", err)
		}
	}
	if err := tmpl.Execute(outFile, defs); err != nil {
		log.Fatalln("Error executing template:", err)
	}
	// Some write errors are not reported until the file is closed.
	if err := outFile.Close(); err != nil {
		log.Fatalln("Error writing output:", err)
	}
}
