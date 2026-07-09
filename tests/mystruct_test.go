package iprototest

import (
	"database/sql"
	"encoding/hex"
	"errors"
	"testing"
	"time"
	"unsafe"

	"github.com/google/go-cmp/cmp"

	iproto "github.com/my-mail-ru/go-iproto"
	iprototypes "github.com/my-mail-ru/go-iproto/types"
)

func TestMyStructMarshalUnmarshal(t *testing.T) {
	orig := MyStruct{
		Embedded: Embedded{
			EmbeddedInt:    12345,
			EmbeddedString: "test",
		},
		Ints: Ints{
			IntField:  123456789,
			InnerInt:  456789,
			Int8:      0x5A,
			DefInt8:   111,
			Uint8:     222,
			Uint16:    33333,
			Uint32:    44444444,
			Uint64:    5555555555555555,
			DefUint8:  234,
			DefUint16: 34567,
			DefUint32: 4567890,
			DefUint64: 5678901234,
			Clipped:   65533,
		},
		String:                "test",
		DefString:             "Test",
		DflString:             "TestDflString",
		SignedLenString:       "TestSignedLenString",
		StrSlice:              []string{"foo", "bar"},
		Timestamp:             1733506469,
		Float:                 3.14,
		DefFloat:              2.7,
		Double:                3.14159265358979323846264338327950288419716939937510582097494459,
		DefDouble:             2.718281828459045235360287471352,
		Bytes:                 []byte("test1234"),
		DefBytes:              iprototypes.Bytes("zxcvbnm"),
		BER:                   0x9999888877776666,
		DefBER:                0x1111222233334444,
		PlainBoolT:            true,
		PlainBoolF:            false,
		CustomBoolT:           true,
		CustomBoolF:           false,
		CustomCharBoolT:       true,
		CustomCharBoolF:       false,
		DefBoolT:              true,
		DefBoolF:              false,
		IntArray:              [4]int{1, -2, 3, -4},
		UUID:                  [16]byte{0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15},
		MapStringString:       map[string]string{"test": "12345", "foobar": "baz"},
		MapStringStringTagged: map[string]string{"foo": "12312312312", "bar": "1234"},
		Set:                   map[string]struct{}{"one": struct{}{}, "two": struct{}{}},
		MapIntInts: map[int][]Ints{
			1: []Ints{
				{
					IntField: MyInt(1),
					Int8:     1,
				},
				{
					IntField: MyInt(2),
					Int8:     2,
				},
			},
			-1: []Ints{{IntField: MyInt(-1), Int8: -1}},
		},
		MapMapSlice: map[string]map[string][]string{
			"foo": {
				"bar": {"b", "a", "z"},
				"qux": {"x", "y", "z"},
			},
			"key": {
				"valkey": {"1", "2", "3", "4"},
				"keyval": {"vals", "strs"},
			},
		},
		MapSliceMap: map[string][]map[string]string{
			"foo": {
				{
					"k1":   "v1",
					"key2": "val2",
				},
				{
					"key1": "val1",
					"k2":   "v2",
				},
			},
		},
		NestedSlice: [][]string{
			{"who", "cares"},
			{"a", "b", "c", "d"},
		},
		IntPtr: &[]int{123}[0],
		StructPtr: &Ints{
			Uint16: 12345,
		},
		GenericComplex: Event[Ints]{
			Data: Ints{
				Int8:    123,
				DefInt8: iprototypes.Int8(-12),
				Uint8:   129,
				Uint16:  65533,
				Uint32:  65537,
			},
			Type: EventType("STRUCT"),
		},
		GenericSimple: Event[string]{
			Data: "simple string",
			Type: EventType("STRING"),
		},
		GenericSlice: []Event[string]{{
			Data: "foobar",
			Type: EventType("STRING"),
		}, {
			Data: "barbaz",
			Type: EventType("STRING"),
		}},
		GenericPair: Pair[string, int32]{
			First:  "greetings",
			Second: 1000,
		},
		GenericPairComplex: Pair[[]string, int32]{
			First:  []string{"a", "b"},
			Second: -42,
		},
		TimeNano:         time.Unix(1733506469, 123456789),
		TimeNanoExplicit: time.Unix(1733506469, 987654321),
		TimeUnix:         time.Unix(1733506469, 0),
		TimeAlias:        time.Unix(1733506469, 555555555),
		// Optional pointer types
		OptionalInt:       &[]int{42}[0],
		OptionalIntNil:    nil,
		OptionalStr:       &[]string{"hello"}[0],
		OptionalStrNil:    nil,
		OptionalStruct:    &Ints{Uint16: 12345},
		OptionalStructNil: nil,
		// Optional sql.Null types
		OptionalNullStr:      sql.NullString{String: "world", Valid: true},
		OptionalNullStrEmpty: sql.NullString{Valid: false},
		OptionalNullInt64:    sql.NullInt64{Int64: 123456789, Valid: true},
		OptionalNullInt64Nil: sql.NullInt64{Valid: false},
		OptionalNullBool:     sql.NullBool{Bool: true, Valid: true},
		OptionalNullFloat64:  sql.NullFloat64{Float64: 3.14, Valid: true},
		OptionalNullInt32:    sql.NullInt32{Int32: -42, Valid: true},
		OptionalNullInt16:    sql.NullInt16{Int16: 1234, Valid: true},
		OptionalNullByte:     sql.NullByte{Byte: 0xAB, Valid: true},
		OptionalNullTime:     sql.NullTime{Time: time.Unix(1733506469, 123456789), Valid: true},
		OptionalNullTimeU32:  sql.NullTime{Time: time.Unix(1733506469, 0), Valid: true},
		OptionalNullGeneric:  sql.Null[int64]{V: 999, Valid: true},
		OptionalNullFloat32:  sql.Null[float32]{V: 2.5, Valid: true},
		// Backwards compatibility: non-optional sql.Null (serialized as plain struct)
		NonOptionalNull: sql.NullString{String: "compat", Valid: true},
		// Tag promotion: partial tags
		GenericPairPartial: Pair[string, int32]{
			First:  "hi",
			Second: 12345,
		},
		// Tag promotion: sql.Null[T] with full tag
		GenericNullPair: Pair[sql.Null[string], int32]{
			First:  sql.Null[string]{V: "test", Valid: true},
			Second: 42,
		},
		// Tag promotion: sql.Null[T] with partial fill
		GenericNullEvent: Event[sql.Null[int64]]{
			Data: sql.Null[int64]{V: 999, Valid: true},
			Type: EventType("INT"),
		},
		// Tag promotion: sql.Null[T] without "optional" (width 0, tag goes to int32)
		GenericNullSkip: Pair[sql.Null[string], int32]{
			First:  sql.Null[string]{V: "noopt", Valid: true},
			Second: 42,
		},
		// Tag promotion: optional pointer type-parameter field
		GenericOptPtr: Event[*string]{
			Data: &[]string{"ptrdata"}[0],
			Type: EventType("PTR"),
		},
		GenericOptPtrNil: Event[*string]{
			Data: nil,
			Type: EventType("PTR"),
		},
		// Tag promotion: map type-parameter field
		GenericMap: Event[map[string]int]{
			Data: map[string]int{"k": 7},
			Type: EventType("MAP"),
		},
	}

	bytes, err := orig.MarshalIProto(nil)
	if err != nil {
		t.Fatal(err)
	}

	t.Log("\n" + hex.Dump(bytes))

	var got MyStruct

	if _, err = got.UnmarshalIProto(bytes); err != nil {
		t.Fatal(err)
	}

	if diff := cmp.Diff(orig, got); diff != "" {
		t.Fatal("unexpected difference (-want +got)\n", diff)
	}
}

func TestBoundCheck(t *testing.T) {
	_, err := MyStruct{
		Ints:      Ints{Clipped: 123456},
		IntPtr:    new(int),
		StructPtr: &Ints{},
	}.MarshalIProto(nil)

	if !errors.Is(err, iproto.ErrOverflow) {
		t.Errorf("got %v, want iproto.ErrOverflow", err)
	}
}

func TestSliceLeak(t *testing.T) {
	data := MyStruct{
		String:    "test",
		DefString: "Test",
		Bytes:     []byte("test1234"),
		DefBytes:  iprototypes.Bytes("zxcv9876"),
		IntPtr:    new(int),
		StructPtr: &Ints{},
	}

	buf, err := data.MarshalIProto(nil)
	if err != nil {
		t.Fatal("MarshalIProto:", err)
	}

	var got MyStruct
	if _, err = got.UnmarshalIProto(buf); err != nil {
		t.Fatal("UnmarshalIProto:", err)
	}

	if isPtrInSlice(buf, unsafe.SliceData(got.Bytes)) {
		t.Fatal("Bytes field leaks buf's underlying array")
	}

	if isPtrInSlice(buf, unsafe.SliceData(got.DefBytes)) {
		t.Fatal("DefBytes field leaks buf's underlying array")
	}

	if isPtrInSlice(buf, stringData(got.String)) {
		t.Fatal("String field leaks buf's underlying array")
	}

	if isPtrInSlice(buf, stringData(got.DefString)) {
		t.Fatal("DefString field leaks buf's underlying array")
	}
}

func isPtrInSlice(sl []byte, ptr *byte) bool {
	start := uintptr(unsafe.Pointer(unsafe.SliceData(sl)))
	end := start + uintptr(cap(sl))
	uptr := uintptr(unsafe.Pointer(ptr))

	return start <= uptr && uptr < end
}

type stringHeader struct {
	data   *byte
	length int
}

// like unsafe.StringData but works with defined types without explicit type conversion (which may result in copying)
func stringData[S ~string](s S) *byte {
	return (*stringHeader)(unsafe.Pointer(&s)).data
}
