// Copyright © 2026 The ELPS authors

package funname

import "testing"

func TestDisplay(t *testing.T) {
	for fid, want := range map[string]string{
		"_fun1":                      "lambda",
		"_fun18446744073709551615":   "lambda",
		"_validation_fun_00000017":   "validator",
		"_validation_fun_3":          "validator",
		"_fun":                       "_fun",
		"_fun1x":                     "_fun1x",
		"_function":                  "_function",
		"_validation_fun_":           "_validation_fun_",
		"my_fun1":                    "my_fun1",
		"<builtin-function ``car''>": "<builtin-function ``car''>",
		"typedef":                    "typedef",
		"":                           "",
	} {
		if got := Display(fid); got != want {
			t.Errorf("Display(%q) = %q, want %q", fid, got, want)
		}
	}
}
