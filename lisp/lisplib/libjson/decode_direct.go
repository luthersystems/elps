// Copyright © 2026 The ELPS authors

package libjson

import (
	"encoding/json"
	"errors"
	"math"
	"strconv"
	"strings"
	"unicode/utf8"

	"github.com/luthersystems/elps/internal/jsonraw"
	"github.com/luthersystems/elps/lisp"
)

// loadDirect decodes b straight into LVals, without the intermediate
// map[string]any / []any tree that json.Unmarshal builds (elps#689).  ok is
// false when the direct decoder declines b; LoadWith then decodes it the
// original two-step way.  See directDecoder.
func (s *Serializer) loadDirect(b []byte, opts LoadOpts) (*lisp.LVal, bool) {
	d := directDecoder[[]byte]{src: b, opts: opts, validUTF8: utf8.Valid}
	return d.document()
}

// loadDirectString is loadDirect for a document held in a string, as
// json:load-string holds it.  It reads the string in place, where
// json:load-string used to copy it to bytes first, and each string it
// decodes without an escape is a substring of the document, not a copy.  A
// substring keeps the whole document alive, so the caller passes only a
// document of at most directShareMax bytes.
func loadDirectString(src string, opts LoadOpts) (*lisp.LVal, bool) {
	d := directDecoder[string]{src: src, opts: opts, validUTF8: utf8.ValidString}
	return d.document()
}

// directShareMax is the largest string document whose decoded strings share
// its memory (see loadDirectString).  A program that keeps one short string
// of a larger document would keep all of it, so a larger document is copied
// to bytes first, as every document used to be.
const directShareMax = 32 << 10

// maxDirectDepth is the nesting depth past which both JSON engines refuse a
// document (maxNestingDepth in encoding/json and in encoding/json/jsontext).
const maxDirectDepth = 10_000

// directText is what the direct decoder reads: the bytes LoadWith takes, or
// the string json:load-string holds.  It is a type parameter so that one
// decoder, with one copy of the grammar, reads both without a copy.
type directText interface{ ~[]byte | ~string }

// directDecoder decodes a JSON document into LVals in a single pass that
// also checks the document's grammar (elps#1026).  It used to run only after
// json.Valid had accepted the document, which read every document twice.
//
// It is therefore a second reader of JSON beside encoding/json.  Whenever it
// accepts a document, encoding/json must accept it too, and the value must
// be the one the two-step decode (loadIndirect) gives, on both JSON engines:
// a node that decoded a transaction's JSON differently from another would
// split the endorsements.  Four rules keep that true.
//
//   - The grammar it checks itself is the part of RFC 8259 outside strings:
//     the whitespace, the three literals, the number syntax and the structure
//     of arrays and objects, with encoding/json's nesting limit.
//   - It finds where a string ends and refuses the control characters RFC
//     8259 forbids in one.  It takes a string with no escape and valid UTF-8
//     verbatim, which is what encoding/json makes of it; any other string goes
//     to encoding/json, which owns the escape, surrogate and invalid-UTF-8
//     rules and refuses a bad escape.
//   - It declines (fail) on anything it would have to report: bad grammar, a
//     nesting deeper than maxDirectDepth, a number out of range, an array or
//     object over MaxAlloc.  The two-step decode then decides, so every error
//     value and message is the one that path gives.  Declining a document
//     encoding/json accepts costs time only, while accepting one it refuses
//     would change a result, so the decoder declines whenever it is unsure.
//   - FuzzLoadJSON compares it with the two-step decode, for bytes and for
//     strings, with plain, string and exact numbers and with MaxAlloc set.
//     CI fuzzes on the v2 engine and runs the seeds on both, because the
//     differential holds only on the engine it runs on.
type directDecoder[T directText] struct {
	src T
	// validUTF8 is utf8.Valid or utf8.ValidString, whichever reads a T.
	validUTF8 func(T) bool
	// stack is scratch space shared by every array being decoded, so each
	// array's final cell slice is allocated once at its exact length.
	stack []*lisp.LVal
	// texts owns short strings copied from byte input. See retainText.
	texts strings.Builder
	opts  LoadOpts
	i     int
	// depth is the number of arrays and objects open at d.i.
	depth int
	fail  bool
}

// document decodes the whole document: one value, with nothing but
// whitespace around it.
func (d *directDecoder[T]) document() (*lisp.LVal, bool) {
	v := d.value()
	if d.fail {
		return nil, false
	}
	d.skipSpace()
	if d.i != len(d.src) {
		return nil, false
	}
	return v, true
}

func (d *directDecoder[T]) skipSpace() {
	src, i := d.src, d.i
	for i < len(src) {
		switch src[i] {
		case ' ', '\t', '\n', '\r':
			i++
			continue
		}
		break
	}
	d.i = i
}

func (d *directDecoder[T]) value() *lisp.LVal {
	d.skipSpace()
	if d.i >= len(d.src) {
		d.fail = true
		return nil
	}
	switch d.src[d.i] {
	case '{':
		return d.object()
	case '[':
		return d.array()
	case '"':
		s := d.str()
		if d.fail {
			return nil
		}
		return lisp.String(s)
	case 't':
		return d.literal("true", lisp.Bool(true))
	case 'f':
		return d.literal("false", lisp.Bool(false))
	case 'n':
		return d.literal("null", lisp.Nil())
	default:
		return d.number()
	}
}

// literal decodes lit, whose first byte is at d.i, as v.
func (d *directDecoder[T]) literal(lit string, v *lisp.LVal) *lisp.LVal {
	if len(d.src)-d.i < len(lit) || string(d.src[d.i:d.i+len(lit)]) != lit {
		d.fail = true
		return nil
	}
	d.i += len(lit)
	return v
}

// enter opens an array or object.  The decoder declines a document nested
// deeper than both engines accept, which also bounds its own recursion.
func (d *directDecoder[T]) enter() bool {
	d.depth++
	if d.depth > maxDirectDepth {
		d.fail = true
		return false
	}
	d.i++ // '{' or '['
	d.skipSpace()
	return true
}

// next reads the byte after an array element or object member.  It returns
// true for a comma, which another element or member follows.  Any other
// byte must be end, the ']' or '}' that closes the array or object.
func (d *directDecoder[T]) next(end byte) bool {
	d.skipSpace()
	if d.i >= len(d.src) {
		d.fail = true
		return false
	}
	c := d.src[d.i]
	d.i++
	if c == ',' {
		return true
	}
	if c != end {
		d.fail = true
	}
	d.depth--
	return false
}

func (d *directDecoder[T]) object() *lisp.LVal {
	if !d.enter() {
		return nil
	}
	m := make(map[string]any)
	if d.i < len(d.src) && d.src[d.i] == '}' {
		d.i++
		d.depth--
		return jsonraw.Wrap(m)
	}
	for {
		d.skipSpace()
		if d.i >= len(d.src) || d.src[d.i] != '"' {
			d.fail = true
			return nil
		}
		k := d.str()
		if d.fail {
			return nil
		}
		d.skipSpace()
		if d.i >= len(d.src) || d.src[d.i] != ':' {
			d.fail = true
			return nil
		}
		d.i++
		v := d.value()
		if d.fail {
			return nil
		}
		m[k] = v
		if !d.next('}') {
			break
		}
	}
	if d.fail || d.opts.MaxAlloc > 0 && len(m) > d.opts.MaxAlloc {
		d.fail = true
		return nil
	}
	return jsonraw.Wrap(m)
}

func (d *directDecoder[T]) array() *lisp.LVal {
	if !d.enter() {
		return nil
	}
	if d.i < len(d.src) && d.src[d.i] == ']' {
		d.i++
		d.depth--
		return lisp.Cells{}.Vector()
	}
	base := len(d.stack)
	for {
		v := d.value()
		if d.fail {
			return nil
		}
		d.stack = append(d.stack, v)
		if !d.next(']') {
			break
		}
	}
	n := len(d.stack) - base
	if d.fail || d.opts.MaxAlloc > 0 && n > d.opts.MaxAlloc {
		d.fail = true
		return nil
	}
	cells := make([]*lisp.LVal, n)
	copy(cells, d.stack[base:])
	clear(d.stack[base:])
	d.stack = d.stack[:base]
	return lisp.Vector(cells)
}

// str decodes the string whose opening quote is at d.i.
//
// The scan skips the byte after each backslash, so it ends at the same
// quote as encoding/json whenever the string's escapes are valid, and
// encoding/json refuses the string when they are not.
func (d *directDecoder[T]) str() string {
	src := d.src
	start := d.i
	escaped, ascii := false, true
	i := start + 1
	for ; i < len(src); i++ {
		c := src[i]
		if c == '"' {
			break
		}
		switch {
		case c < 0x20:
			d.fail = true
			return ""
		case c == '\\':
			escaped = true
			i++
		case c >= utf8.RuneSelf:
			ascii = false
		}
	}
	if i >= len(src) {
		d.fail = true
		return ""
	}
	d.i = i + 1
	if body := src[start+1 : i]; !escaped && (ascii || d.validUTF8(body)) {
		return d.retainText(body)
	}
	var s string
	if err := json.Unmarshal([]byte(src[start:d.i]), &s); err != nil {
		d.fail = true
	}
	return s
}

// retainText shares one allocation across short keys and values copied
// from byte input. A string that outlives the document keeps at most one
// 64-byte block alive. That costs less than one LVal on 64-bit systems
// and preserves most of the allocation savings in BenchmarkJSONRecords.
//
// Builder appends leave earlier strings intact. String input already shares
// storage, and Go handles zero or one byte without allocating. Give strings
// over a quarter block their own storage to limit unused space at the end.
func (d *directDecoder[T]) retainText(raw T) string {
	const maxBlock = 64
	b, ok := any(raw).([]byte)
	if !ok || len(b) < 2 || len(b) > maxBlock/4 || len(d.src) < maxBlock {
		return string(raw)
	}
	if len(b) > d.texts.Cap()-d.texts.Len() {
		// Start small when the document has few strings. Grow without
		// copying the previous block, which the decoded values still use.
		size := min(maxBlock, max(16, len(b), 2*d.texts.Cap()))
		d.texts.Reset()
		d.texts.Grow(size)
	}
	start := d.texts.Len()
	d.texts.Write(b)
	return d.texts.String()[start:]
}

// number decodes the number at d.i.  It checks the number grammar of RFC
// 8259, then converts the text as the two-step decode does.
func (d *directDecoder[T]) number() *lisp.LVal {
	src := d.src
	start := d.i
	i := start
	if i < len(src) && src[i] == '-' {
		i++
	}
	switch {
	case i < len(src) && src[i] == '0':
		// A digit after a leading zero is not part of the number, so the
		// caller finds it where it wants a delimiter and declines.
		i++
	case i < len(src) && '1' <= src[i] && src[i] <= '9':
		i = skipDigits(src, i+1)
	default:
		d.fail = true
		return nil
	}
	if i < len(src) && src[i] == '.' {
		j := skipDigits(src, i+1)
		if j == i+1 {
			d.fail = true
			return nil
		}
		i = j
	}
	if i < len(src) && (src[i] == 'e' || src[i] == 'E') {
		i++
		if i < len(src) && (src[i] == '+' || src[i] == '-') {
			i++
		}
		j := skipDigits(src, i)
		if j == i {
			d.fail = true
			return nil
		}
		i = j
	}
	d.i = i
	// Each branch below converts raw to a string of its own.  Only the
	// string-numbers result keeps the string.  The parsers do not, so the
	// compiler keeps their short argument on the stack.  One shared string
	// escaped through the string-numbers branch and cost an allocation for
	// every number in every mode.
	raw := src[start:i]
	if d.opts.StringNumbers {
		return lisp.String(d.retainText(raw))
	}
	if d.opts.ExactIntegers {
		// A short canonical int is what loadNumber makes of the same text.
		if n, ok := smallCanonicalInt(raw); ok {
			return lisp.SharedInt(n)
		}
		v := loadNumber(string(raw))
		if v.IsError() {
			d.fail = true
			return nil
		}
		return v
	}
	f, err := strconv.ParseFloat(string(raw), 64)
	if err != nil {
		d.fail = true
		return nil
	}
	return lisp.Float(f)
}

// skipDigits returns the index of the first byte at or after i of src that
// is not a decimal digit.
func skipDigits[T directText](src T, i int) int {
	for i < len(src) && '0' <= src[i] && src[i] <= '9' {
		i++
	}
	return i
}

// strictDecoder decodes a document for loadStrict, which accepts only the
// spelling the plain encoder writes: no whitespace, members in key order
// with no key repeated, and canonical escapes and number text.  It runs only
// on a document json.Valid has accepted, so it checks no grammar, and it
// reports the first spelling rule the document breaks.
type strictDecoder struct {
	b []byte
	// stack is scratch space shared by every array being decoded, so each
	// array's final cell slice is allocated once at its exact length.
	stack    []*lisp.LVal
	err      error
	semantic typedDecoder
	opts     LoadOpts
	i        int
	fail     bool
}

func (d *strictDecoder) skipSpace() {
	for d.i < len(d.b) {
		switch d.b[d.i] {
		case ' ', '\t', '\n', '\r':
			d.reject(errors.New("json: non-canonical whitespace"))
			d.i++
		default:
			return
		}
	}
}

// value decodes one value. The document is known to be valid JSON, so the
// decoder never checks grammar, only the spelling and the semantic
// conditions of LoadOpts.
func (d *strictDecoder) value() *lisp.LVal {
	d.skipSpace()
	switch c := d.b[d.i]; c {
	case '{':
		return d.object()
	case '[':
		return d.array()
	case '"':
		return lisp.String(string(d.str()))
	case 't':
		d.i += 4
		return lisp.Bool(true)
	case 'f':
		d.i += 5
		return lisp.Bool(false)
	case 'n':
		d.i += 4
		return lisp.Nil()
	default:
		return d.number()
	}
}

func (d *strictDecoder) object() *lisp.LVal {
	d.i++ // '{'
	m := make(map[string]any)
	d.skipSpace()
	if d.b[d.i] == '}' {
		d.i++
		return jsonraw.Wrap(m)
	}
	prev := ""
	for {
		d.skipSpace()
		k := string(d.str())
		if d.fail {
			return nil
		}
		if len(m) > 0 && prev >= k {
			d.reject(errors.New("json: members out of order or duplicated"))
			return nil
		}
		prev = k
		d.skipSpace()
		d.i++ // ':'
		v := d.value()
		if d.fail {
			return nil
		}
		m[k] = v
		d.skipSpace()
		c := d.b[d.i]
		d.i++
		if c == '}' {
			break
		}
	}
	if d.opts.MaxAlloc > 0 && len(m) > d.opts.MaxAlloc {
		d.reject(errors.New("json: allocation limit"))
		return nil
	}
	return jsonraw.Wrap(m)
}

func (d *strictDecoder) array() *lisp.LVal {
	d.i++ // '['
	base := len(d.stack)
	d.skipSpace()
	if d.b[d.i] == ']' {
		d.i++
		return lisp.Cells{}.Vector()
	}
	for {
		v := d.value()
		if d.fail {
			return nil
		}
		d.stack = append(d.stack, v)
		d.skipSpace()
		c := d.b[d.i]
		d.i++
		if c == ']' {
			break
		}
	}
	n := len(d.stack) - base
	if d.opts.MaxAlloc > 0 && n > d.opts.MaxAlloc {
		d.reject(errors.New("json: allocation limit"))
		return nil
	}
	cells := make([]*lisp.LVal, n)
	copy(cells, d.stack[base:])
	clear(d.stack[base:])
	d.stack = d.stack[:base]
	return lisp.Vector(cells)
}

func (d *strictDecoder) reject(err error) {
	d.fail = true
	if d.err == nil {
		d.err = err
	}
}

// str decodes the string at d.i, which must be spelled as the encoder
// writes it.
func (d *strictDecoder) str() []byte {
	d.semantic.b, d.semantic.i = d.b, d.i
	s, err := d.semantic.rawString()
	d.i = d.semantic.i
	if err != nil {
		d.reject(err)
		return nil
	}
	return s
}

func (d *strictDecoder) number() *lisp.LVal {
	start := d.i
	for d.i < len(d.b) {
		switch d.b[d.i] {
		case '-', '+', '.', 'e', 'E', '0', '1', '2', '3', '4', '5', '6', '7', '8', '9':
			d.i++
			continue
		}
		break
	}
	// See directDecoder.number for why each branch converts raw itself.
	raw := d.b[start:d.i]
	text := string(raw)
	if _, ok := smallCanonicalInt(raw); !ok && !d.strictInt(text) {
		// The text is a float, or integer text too large for an int.
		// The encoder writes such a value only through
		// appendJSONFloat, so the text is canonical only when it is
		// that rendering.  Integer text past int64 needs the check
		// too: the encoder writes 1e23 as "1e+23", never as 24
		// digits (luthersystems/elps#943).
		f, err := strconv.ParseFloat(text, 64)
		if err != nil || math.IsInf(f, 0) || string(appendJSONFloat(nil, f)) != text {
			d.reject(errors.New("json: non-canonical number"))
			return nil
		}
	}
	if d.opts.StringNumbers {
		return lisp.String(string(raw))
	}
	if d.opts.ExactIntegers {
		// A short canonical int is what loadNumber makes of the same text.
		if n, ok := smallCanonicalInt(raw); ok {
			return lisp.SharedInt(n)
		}
		v := loadNumber(string(raw))
		if v.IsError() {
			d.reject(lisp.GoError(v))
			return nil
		}
		return v
	}
	f, err := strconv.ParseFloat(string(raw), 64)
	if err != nil {
		d.reject(err)
		return nil
	}
	return lisp.Float(f)
}

// strictInt reports whether the strict number check takes text, a valid
// JSON number, as an int with no float comparison.  The encoder writes every
// int as integer text that fits a lisp int.
//
// Under ExactIntegers it leaves larger integer text to loadNumber, which
// applies the same float comparison and raises json:integer-range-error.
// The strict check must not replace that condition with its own.
func (d *strictDecoder) strictInt(text string) bool {
	if !isJSONInteger(text) {
		return false
	}
	if d.opts.ExactIntegers && !d.opts.StringNumbers {
		return true
	}
	_, err := strconv.ParseInt(text, 10, strconv.IntSize)
	return err == nil
}

// loadStrict decodes b with the Strict spelling checks of LoadOpts.
func loadStrict(b []byte, opts LoadOpts) (*lisp.LVal, error) {
	if !json.Valid(b) {
		return nil, errors.New("json: invalid JSON")
	}
	d := strictDecoder{b: b, opts: opts}
	v := d.value()
	d.skipSpace()
	if d.fail {
		return nil, d.err
	}
	if d.i != len(b) {
		return nil, errors.New("json: trailing bytes")
	}
	return v, nil
}
