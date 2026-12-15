// Copyright © 2026 The ELPS authors

package libtime_test

import (
	"reflect"
	"testing"
	"time"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib/libjson"
	"github.com/luthersystems/elps/lisp/lisplib/libtime"
	"github.com/stretchr/testify/require"
)

// TestDurableTimeCodecMatchesForeign pins that an embedder that registered
// the time native as a ForeignCodec under its own name keeps its
// Fingerprint when it moves to DurableTimeCodec.WithName.
func TestDurableTimeCodecMatchesForeign(t *testing.T) {
	t.Parallel()
	foreign := libjson.ForeignCodec{
		Type:    reflect.TypeOf(libtime.Time(time.Time{}).Native),
		Name:    "embedder:time",
		Version: 1,
		Save:    libtime.DurableTimeCodec.Save,
		Load:    libtime.DurableTimeCodec.Load,
	}
	a, err := libjson.NewFrozenDurableRegistry(foreign)
	require.NoError(t, err)
	b, err := libjson.NewFrozenDurableRegistry(libtime.DurableTimeCodec.WithName("embedder:time"))
	require.NoError(t, err)
	require.Equal(t, a.Fingerprint(), b.Fingerprint())
	require.Contains(t, b.Fingerprint(), `"type":"github.com/luthersystems/elps/lisp/lisplib/libtime.ownedTime"`)
}

// TestDurableTimeCodecs dumps and loads a time and a duration.  A time
// loads as the same instant in UTC.
func TestDurableTimeCodecs(t *testing.T) {
	t.Parallel()
	env := timeTestEnv(t)
	reg, err := libjson.NewFrozenDurableRegistry(libtime.DurableTimeCodec, libtime.DurableDurationCodec)
	require.NoError(t, err)
	at := time.Date(2026, 10, 8, 12, 30, 0, 123456789, time.FixedZone("X", 3600))
	v := lisp.QExpr([]*lisp.LVal{libtime.Time(at), libtime.Duration(90 * time.Second)})
	b, err := libjson.DumpDurable(env, v, reg)
	require.NoError(t, err)
	require.Contains(t, string(b), `"2026-10-08T11:30:00.123456789Z"`)
	got, err := libjson.LoadDurable(env, b, reg)
	require.NoError(t, err)
	require.Len(t, got.Cells, 2)
	gotTime, ok := libtime.Get(got.Cells[0])
	require.True(t, ok)
	require.True(t, gotTime.Equal(at))
	require.Equal(t, time.UTC, gotTime.Location())
	gotDur, ok := libtime.GetDuration(got.Cells[1])
	require.True(t, ok)
	require.Equal(t, 90*time.Second, gotDur)
}

func TestDurableTimeCodecUTCYearRange(t *testing.T) {
	t.Parallel()
	env := timeTestEnv(t)
	reg, err := libjson.NewFrozenDurableRegistry(libtime.DurableTimeCodec)
	require.NoError(t, err)
	for _, tc := range []struct {
		stamp   string
		wantErr string
	}{
		{"0000-01-01T00:00:00+01:00", "elps:time: time has UTC year -1, outside of 0 to 9999"},
		{"0000-01-01T01:00:00+01:00", ""},
		{"9999-12-31T18:59:59-05:00", ""},
		{"9999-12-31T23:59:59-05:00", "elps:time: time has UTC year 10000, outside of 0 to 9999"},
	} {
		t.Run(tc.stamp, func(t *testing.T) {
			v := env.LoadString("test", `(time:parse-rfc3339 "`+tc.stamp+`")`)
			require.NoError(t, lisp.GoError(v))
			b, err := libjson.DumpDurable(env, v, reg)
			if tc.wantErr != "" {
				require.ErrorContains(t, err, tc.wantErr, "dumped %s", b)
				return
			}
			require.NoError(t, err)
			got, err := libjson.LoadDurable(env, b, reg)
			require.NoError(t, err)
			require.True(t, lisp.True(got.Equal(v)))
		})
	}
}

// TestNewDurableTimeCodecNamesErrors pins that a codec from
// NewDurableTimeCodec or NewDurableDurationCodec names its own name in its
// errors, has the Fingerprint of the WithName copy, and saves the same
// payload as the elps codec.
func TestNewDurableTimeCodecNamesErrors(t *testing.T) {
	t.Parallel()
	env := timeTestEnv(t)
	tc := libtime.NewDurableTimeCodec("embedder:time")
	dc := libtime.NewDurableDurationCodec("embedder:duration")

	_, err := tc.Save(env, lisp.Int(1))
	require.EqualError(t, err, "embedder:time: not a time value")
	_, err = tc.Load(env, 1, lisp.Int(1))
	require.EqualError(t, err, "embedder:time: payload is not a string")
	_, err = tc.Load(env, 1, lisp.String("x"))
	require.ErrorContains(t, err, "embedder:time: ")
	_, err = dc.Save(env, lisp.Int(1))
	require.EqualError(t, err, "embedder:duration: not a duration")
	_, err = dc.Load(env, 1, lisp.String("x"))
	require.EqualError(t, err, "embedder:duration: payload is not an integer")

	at := libtime.Time(time.Date(2026, 10, 8, 12, 30, 0, 1, time.FixedZone("X", 3600)))
	want, err := libtime.DurableTimeCodec.Save(env, at)
	require.NoError(t, err)
	got, err := tc.Save(env, at)
	require.NoError(t, err)
	require.Equal(t, want.Str, got.Str)

	a, err := libjson.NewFrozenDurableRegistry(libtime.DurableTimeCodec.WithName("embedder:time"), libtime.DurableDurationCodec.WithName("embedder:duration"))
	require.NoError(t, err)
	b, err := libjson.NewFrozenDurableRegistry(tc, dc)
	require.NoError(t, err)
	require.Equal(t, a.Fingerprint(), b.Fingerprint())
}
