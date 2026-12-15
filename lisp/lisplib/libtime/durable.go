// Copyright © 2026 The ELPS authors

package libtime

import (
	"fmt"
	"time"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/libjson"
)

// Durable typed JSON names of the codecs this package declares.  An
// embedder that already saves documents under another name registers the
// codec with WithName.
const (
	DurableTimeName     = "elps:time"
	DurableDurationName = "elps:duration"
)

// DurableTimeCodec is the durable codec of time values (Time).  A time
// saves as its instant in UTC, RFC 3339 with nanoseconds, and loads in
// UTC.  Save refuses a time whose UTC year is outside 0000 to 9999:
// RFC 3339 has four-digit years, so Load could not read that text back,
// and a saved document must always load (a zone offset can move a valid
// local time such as 9999-12-31T23:59:59-05:00 into year 10000).
// The location is not saved, because its rules come from the host's
// timezone database, which peers do not share.
var DurableTimeCodec = NewDurableTimeCodec(DurableTimeName)

// NewDurableTimeCodec returns DurableTimeCodec registered under name, with
// errors that name it.  An embedder that already saves time values under
// its own name uses it in place of DurableTimeCodec.WithName, which keeps
// the errors of DurableTimeName.  The saved payload does not depend on name.
// Bind the result to a package-level var: the elpsdurablenative analyzer
// counts a codec only in a package-level value.
func NewDurableTimeCodec(name string) libjson.DurableCodec[ownedTime] {
	return libjson.DurableCodec[ownedTime]{
		Name:    name,
		Version: 1,
		Save: func(_ *lisp.LEnv, v *lisp.LVal) (*lisp.LVal, error) {
			t, ok := Get(v)
			if !ok {
				return nil, fmt.Errorf("%s: not a time value", name)
			}
			u := t.UTC()
			// Our own message, not MarshalText's, so the error text a
			// transaction sees does not depend on the Go version
			// (luthersystems/elps#928; libjson's native walker does the same).
			if y := u.Year(); y < 0 || y > 9999 {
				return nil, fmt.Errorf("%s: time has UTC year %d, outside of 0 to 9999", name, y)
			}
			return lisp.String(u.Format(time.RFC3339Nano)), nil
		},
		Load: func(_ *lisp.LEnv, _ int, p *lisp.LVal) (*lisp.LVal, error) {
			if p.Type != lisp.LString {
				return nil, fmt.Errorf("%s: payload is not a string", name)
			}
			t, err := time.Parse(time.RFC3339Nano, p.Str)
			if err != nil {
				return nil, fmt.Errorf("%s: %w", name, err)
			}
			return Time(t.UTC()), nil
		},
	}
}

// DurableDurationCodec is the durable codec of durations (Duration).  A
// duration saves as its integer number of nanoseconds.
var DurableDurationCodec = NewDurableDurationCodec(DurableDurationName)

// NewDurableDurationCodec returns DurableDurationCodec registered under
// name, with errors that name it, as NewDurableTimeCodec does for times.
func NewDurableDurationCodec(name string) libjson.DurableCodec[time.Duration] {
	return libjson.DurableCodec[time.Duration]{
		Name:    name,
		Version: 1,
		Save: func(_ *lisp.LEnv, v *lisp.LVal) (*lisp.LVal, error) {
			d, ok := GetDuration(v)
			if !ok {
				return nil, fmt.Errorf("%s: not a duration", name)
			}
			return lisp.SharedInt(int(d)), nil
		},
		Load: func(_ *lisp.LEnv, _ int, p *lisp.LVal) (*lisp.LVal, error) {
			if p.Type != lisp.LInt {
				return nil, fmt.Errorf("%s: payload is not an integer", name)
			}
			return Duration(time.Duration(p.Int)), nil
		},
	}
}
