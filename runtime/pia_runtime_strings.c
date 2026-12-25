#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <errno.h>
#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void pia_buf_init(PiaBuf *buffer) {
    buffer->data = NULL;
    buffer->len = 0;
    buffer->capacity = 0;
}

void pia_buf_grow(PiaBuf *buffer, size_t extra) {
    size_t needed = pia_checked_size_add(buffer->len, pia_checked_size_add(extra, 1));
    if (needed <= buffer->capacity) return;
    size_t capacity = buffer->capacity == 0 ? 32 : buffer->capacity;
    while (capacity < needed) {
        if (capacity > SIZE_MAX / 2) {
            capacity = needed;
            break;
        }
        capacity *= 2;
    }
    buffer->data = (char *)pia_xrealloc(buffer->data, capacity);
    buffer->capacity = capacity;
}

void pia_buf_add_len(PiaBuf *buffer, const char *data, size_t len) {
    pia_buf_grow(buffer, len);
    if (len) memcpy(buffer->data + buffer->len, data, len);
    buffer->len += len;
    buffer->data[buffer->len] = '\0';
}

void pia_buf_add(PiaBuf *buffer, const char *data) { pia_buf_add_len(buffer, data, strlen(data)); }
void pia_buf_char(PiaBuf *buffer, char value) { pia_buf_add_len(buffer, &value, 1); }

void pia_buf_int(PiaBuf *buffer, long long value) {
    char scratch[64];
    snprintf(scratch, sizeof(scratch), "%lld", value);
    pia_buf_add(buffer, scratch);
}

void pia_buf_float(PiaBuf *buffer, double value) {
    char scratch[64];
    snprintf(scratch, sizeof(scratch), "%.12g", value);
    pia_buf_add(buffer, scratch);
}

static void pia_render_depth(PiaBuf *buffer, PValue value, size_t depth) {
    if (depth > PIA_MAX_VALUE_DEPTH) pia_runtime_error("value nesting too deep");
    switch (value.tag) {
        case P_UNIT: pia_buf_add(buffer, "unit"); return;
        case P_DICTIONARY: pia_buf_add(buffer, "<dictionary>"); return;
        case P_FUNCTION: pia_buf_add(buffer, "<function>"); return;
        case P_BUILDER: pia_buf_add(buffer, "<string-builder>"); return;
        case P_BOOL: pia_buf_add(buffer, value.bool_value ? "true" : "false"); return;
        case P_INT: pia_buf_int(buffer, value.int_value); return;
        case P_FLOAT: pia_buf_float(buffer, value.float_value); return;
        case P_STR:
        case P_BYTES: pia_buf_add_len(buffer, value.data, value.len); return;
        case P_LIST:
            if (value.name != NULL && strcmp(value.name, "map") == 0) {
                pia_buf_char(buffer, '{');
                for (size_t index = 0; index < value.item_count; index++) {
                    if (index) pia_buf_add(buffer, ", ");
                    pia_render_depth(buffer,
                                     value.items[index].item_count > 0 ? value.items[index].items[0] : pia_unit(),
                                     depth + 1);
                    pia_buf_add(buffer, ": ");
                    pia_render_depth(buffer,
                                     value.items[index].item_count > 1 ? value.items[index].items[1] : pia_unit(),
                                     depth + 1);
                }
                pia_buf_char(buffer, '}');
                return;
            }
            if (value.name != NULL && strcmp(value.name, "set") == 0) {
                pia_buf_char(buffer, '{');
                for (size_t index = 0; index < value.item_count; index++) {
                    if (index) pia_buf_add(buffer, ", ");
                    pia_render_depth(buffer, value.items[index], depth + 1);
                }
                pia_buf_char(buffer, '}');
                return;
            }
            pia_buf_char(buffer, '[');
            for (size_t index = 0; index < value.item_count; index++) {
                if (index) pia_buf_add(buffer, ", ");
                pia_render_depth(buffer, value.items[index], depth + 1);
            }
            pia_buf_char(buffer, ']');
            return;
        case P_TUPLE:
            pia_buf_char(buffer, '(');
            for (size_t index = 0; index < value.item_count; index++) {
                if (index) pia_buf_add(buffer, ", ");
                pia_render_depth(buffer, value.items[index], depth + 1);
            }
            pia_buf_char(buffer, ')');
            return;
        case P_RECORD:
            pia_buf_add(buffer, value.name == NULL ? "" : value.name);
            pia_buf_char(buffer, '(');
            for (size_t index = 0; index < value.item_count; index++) {
                if (index) pia_buf_add(buffer, ", ");
                pia_buf_add(buffer,
                            (value.field_names != NULL && value.field_names[index] != NULL) ? value.field_names[index]
                                                                                            : "");
                pia_buf_char(buffer, '=');
                pia_render_depth(buffer, value.items[index], depth + 1);
            }
            pia_buf_char(buffer, ')');
            return;
        case P_ENUM:
        case P_EXCEPTION:
            pia_buf_add(buffer, value.name == NULL ? "" : value.name);
            if (value.item_count != 0) {
                pia_buf_char(buffer, '(');
                for (size_t index = 0; index < value.item_count; index++) {
                    if (index) pia_buf_add(buffer, ", ");
                    pia_render_depth(buffer, value.items[index], depth + 1);
                }
                pia_buf_char(buffer, ')');
            }
            return;
    }
}

PValue pia_to_str(PValue value) {
    if (value.tag == P_STR) return value;
    PiaBuf buffer;
    pia_buf_init(&buffer);
    pia_render_depth(&buffer, value, 0);
    PValue result = pia_make(P_STR);
    if (buffer.data == NULL) buffer.data = pia_copy("");
    result.data = buffer.data;
    result.len = buffer.len;
    return result;
}

PValue pia_buf_to_str(PiaBuf *buffer) {
    PValue result = pia_make(P_STR);
    result.data = buffer->data == NULL ? pia_copy("") : buffer->data;
    result.len = buffer->len;
    if (result.data == NULL) pia_fail("out of memory");
    return result;
}

/* String builder behind std_string: a heap PiaBuf carried in the
   P_BUILDER tag (builder structs are GC blocks whose word scan
   reaches the buffer). Pushes are amortized-linear; build copies
   out an immutable str and leaves the builder reusable. */
typedef struct {
    PiaBuf buffer;
} PiaStrBuilder;

static PiaStrBuilder *pia_builder_of(PValue value) {
    if (value.tag != P_BUILDER) pia_fail("string builder required");
    return (PiaStrBuilder *)value.data;
}

PValue pia_builder_new(void) {
    PiaStrBuilder *builder = (PiaStrBuilder *)pia_xmalloc(sizeof(PiaStrBuilder));
    pia_buf_init(&builder->buffer);
    PValue result = pia_make(P_BUILDER);
    result.data = (char *)builder;
    return result;
}

PValue pia_builder_push(PValue builder_value, PValue chunk) {
    PiaStrBuilder *builder = pia_builder_of(builder_value);
    if (chunk.tag != P_STR) pia_fail("builder_push requires str chunk");
    pia_buf_add_len(&builder->buffer, chunk.data, chunk.len);
    return pia_unit();
}

PValue pia_builder_build(PValue builder_value) {
    PiaStrBuilder *builder = pia_builder_of(builder_value);
    return pia_str_len(builder->buffer.data == NULL ? "" : builder->buffer.data, builder->buffer.len);
}

/* `char` values are codepoints carried as P_INT (the checker
   keeps them statically distinct from int). Decoding is strict
   UTF-8 validation mirroring std_string's Pia implementation;
   `chars` is lossy (invalid bytes become U+FFFD), `char_at` is
   strict (invalid encoding before the target yields None). */
static int pia_char_scalar_ok(long long codepoint) {
    return codepoint >= 0 && codepoint <= 0x10FFFF && !(codepoint >= 0xD800 && codepoint <= 0xDFFF);
}

static size_t pia_utf8_decode_one(const unsigned char *data, size_t len, size_t pos, long long *codepoint) {
    unsigned char first = data[pos];
    size_t needed = 0;
    size_t offset = 0;
    long long value = 0;
    long long minimum = 0;
    if (first < 0x80) {
        *codepoint = first;
        return 1;
    }
    if (first >= 0xC2 && first <= 0xDF) {
        needed = 1;
        value = first & 0x1F;
        minimum = 0x80;
    } else if (first >= 0xE0 && first <= 0xEF) {
        needed = 2;
        value = first & 0x0F;
        minimum = 0x800;
    } else if (first >= 0xF0 && first <= 0xF4) {
        needed = 3;
        value = first & 0x07;
        minimum = 0x10000;
    } else {
        return 0;
    }
    if (pos + needed >= len) return 0;
    for (offset = 1; offset <= needed; offset++) {
        unsigned char cont = data[pos + offset];
        if (cont < 0x80 || cont > 0xBF) return 0;
        value = value * 64 + (cont - 0x80);
    }
    if (value < minimum || !pia_char_scalar_ok(value)) return 0;
    *codepoint = value;
    return needed + 1;
}

/* Maximal subpart of an ill-formed sequence (Unicode): leading
   byte plus any following continuation bytes that could still
   have completed it, consumed as one U+FFFD by pia_chars. */
static size_t pia_utf8_invalid_consumed(const unsigned char *data, size_t len, size_t pos) {
    unsigned char first = data[pos];
    size_t needed = 0;
    if (first >= 0xC2 && first <= 0xDF)
        needed = 1;
    else if (first >= 0xE0 && first <= 0xEF)
        needed = 2;
    else if (first >= 0xF0 && first <= 0xF4)
        needed = 3;
    else
        return 1;
    size_t consumed = 1;
    while (consumed <= needed && pos + consumed < len && data[pos + consumed] >= 0x80 && data[pos + consumed] <= 0xBF)
        consumed++;
    return consumed;
}

PValue pia_to_char(PValue value) {
    if (value.tag != P_INT) pia_fail("to_char requires int codepoint");
    if (!pia_char_scalar_ok(value.int_value)) return pia_enum_new("None", 0, NULL);
    {
        PValue codepoint = pia_int(value.int_value);
        return pia_enum_new("Some", 1, &codepoint);
    }
}

PValue pia_char_code(PValue value) {
    if (value.tag != P_INT) pia_fail("char_code requires char");
    return value;
}

PValue pia_char_at(PValue text, PValue index_value) {
    size_t target = 0;
    size_t pos = 0;
    size_t seen = 0;
    if (text.tag != P_STR) pia_fail("char_at requires str");
    if (index_value.tag != P_INT) pia_fail("char_at requires int index");
    if (index_value.int_value < 0) return pia_enum_new("None", 0, NULL);
    target = (size_t)index_value.int_value;
    while (pos < text.len) {
        long long codepoint = 0;
        size_t size = pia_utf8_decode_one((const unsigned char *)text.data, text.len, pos, &codepoint);
        if (size == 0) return pia_enum_new("None", 0, NULL);
        if (seen == target) {
            PValue result = pia_int(codepoint);
            return pia_enum_new("Some", 1, &result);
        }
        seen++;
        pos += size;
    }
    return pia_enum_new("None", 0, NULL);
}

PValue pia_chars(PValue text) {
    PValue *items = NULL;
    size_t count = 0;
    size_t capacity = 0;
    size_t pos = 0;
    if (text.tag != P_STR) pia_fail("chars requires str");
    while (pos < text.len) {
        long long codepoint = 0;
        size_t size = pia_utf8_decode_one((const unsigned char *)text.data, text.len, pos, &codepoint);
        if (size == 0) {
            codepoint = 0xFFFD;
            size = pia_utf8_invalid_consumed((const unsigned char *)text.data, text.len, pos);
        }
        if (count == capacity) {
            capacity = capacity == 0 ? 8 : pia_checked_size_add(capacity, capacity);
            items = (PValue *)pia_xrealloc(items, pia_checked_size_mul(sizeof(PValue), capacity));
        }
        items[count++] = pia_int(codepoint);
        pos += size;
    }
    if (items == NULL) items = (PValue *)pia_xmalloc(sizeof(PValue));
    pia_gc_write_barrier(items, pia_checked_size_mul(sizeof(PValue), count));
    return pia_list(count, items);
}

static long long pia_char_lower_codepoint(long long cp) {
    if (cp >= 65 && cp <= 90) return cp + 32;
    if (cp >= 192 && cp <= 222 && cp != 215) return cp + 32;
    if (cp >= 256 && cp <= 303 && cp != 304) return cp % 2 == 1 ? cp : cp + 1;
    if (cp >= 913 && cp <= 929) return cp + 32;
    if (cp >= 931 && cp <= 939) return cp + 32;
    if (cp >= 1040 && cp <= 1071) return cp + 32;
    if (cp >= 1024 && cp <= 1039) return cp + 80;
    return cp;
}

static long long pia_char_upper_codepoint(long long cp) {
    if (cp >= 97 && cp <= 122) return cp - 32;
    if (cp == 305) return 73;
    if (cp >= 224 && cp <= 254 && cp != 247) return cp - 32;
    if (cp >= 256 && cp <= 303 && cp != 304) return cp % 2 == 0 ? cp : cp - 1;
    if (cp == 962) return 931;
    if (cp >= 945 && cp <= 961) return cp - 32;
    if (cp >= 963 && cp <= 971) return cp - 32;
    if (cp >= 1072 && cp <= 1103) return cp - 32;
    if (cp >= 1104 && cp <= 1119) return cp - 80;
    return cp;
}

PValue pia_char_lower(PValue value) {
    if (value.tag != P_INT) pia_fail("char_lower requires char");
    if (!pia_char_scalar_ok(value.int_value)) pia_fail("char_lower requires a valid character scalar");
    return pia_int(pia_char_lower_codepoint(value.int_value));
}

PValue pia_char_upper(PValue value) {
    if (value.tag != P_INT) pia_fail("char_upper requires char");
    if (!pia_char_scalar_ok(value.int_value)) pia_fail("char_upper requires a valid character scalar");
    return pia_int(pia_char_upper_codepoint(value.int_value));
}

PValue pia_builder_len(PValue builder_value) { return pia_int((long long)pia_builder_of(builder_value)->buffer.len); }

PValue pia_buf_to_bytes(PiaBuf *buffer) {
    PValue result = pia_make(P_BYTES);
    result.data = buffer->data == NULL ? pia_copy("") : buffer->data;
    result.len = buffer->len;
    if (result.data == NULL) pia_fail("out of memory");
    return result;
}

PValue pia_in(PValue needle, PValue haystack) {
    if (haystack.tag == P_LIST && haystack.name != NULL && strcmp(haystack.name, "map") == 0)
        return pia_bool(pia_map_contains(haystack, needle));
    if (haystack.tag == P_LIST && haystack.name != NULL && strcmp(haystack.name, "set") == 0)
        return pia_bool(pia_set_contains_indexed(haystack, needle));
    if (haystack.tag == P_LIST) {
        for (size_t index = 0; index < haystack.item_count; index++)
            if (pia_equal(needle, haystack.items[index])) return pia_bool(1);
        return pia_bool(0);
    }
    if (haystack.tag == P_STR && needle.tag == P_STR) {
        if (needle.len == 0) return pia_bool(1);
        if (needle.len > haystack.len) return pia_bool(0);
        for (size_t index = 0; index + needle.len <= haystack.len; index++)
            if (memcmp(haystack.data + index, needle.data, needle.len) == 0) return pia_bool(1);
        return pia_bool(0);
    }
    pia_fail("`in` requires list or str");
}

/* Shared whole-string parsers behind pia_to_int/pia_to_float and
   their try_parse counterparts: identical grammar (whole string
   consumed, no leading whitespace, finite result). Returns 1 on
   success; on failure *range_error distinguishes out-of-range
   from malformed input, which the fatal variants report
   differently and the fallible variants both map to None. */
static int pia_parse_int_text(PValue value, long long *out, int *range_error) {
    char *end = NULL;
    long long parsed = 0;
    *range_error = 0;
    errno = 0;
    parsed = strtoll(value.data, &end, 10);
    if (errno == ERANGE) {
        *range_error = 1;
        return 0;
    }
    if (value.len == 0 || value.data == NULL || value.data[0] == ' ' || value.data[0] == '\t' ||
        value.data[0] == '\n' || value.data[0] == '\r' || value.data[0] == '\v' || value.data[0] == '\f' ||
        end == value.data || end == NULL || (size_t)(end - value.data) != value.len)
        return 0;
    *out = parsed;
    return 1;
}

static int pia_parse_float_text(PValue value, double *out, int *range_error) {
    char *end = NULL;
    double parsed = 0;
    *range_error = 0;
    errno = 0;
    parsed = strtod(value.data, &end);
    if (errno == ERANGE || !isfinite(parsed)) {
        *range_error = 1;
        return 0;
    }
    if (value.len == 0 || value.data == NULL || value.data[0] == ' ' || value.data[0] == '\t' ||
        value.data[0] == '\n' || value.data[0] == '\r' || value.data[0] == '\v' || value.data[0] == '\f' ||
        end == value.data || end == NULL || (size_t)(end - value.data) != value.len)
        return 0;
    *out = parsed;
    return 1;
}

PValue pia_to_int(PValue value) {
    if (value.tag == P_INT) return value;
    if (value.tag == P_FLOAT) {
        double number = value.float_value;
        double lower = (double)LLONG_MIN;
        if (!isfinite(number) || number < lower || number >= -lower) pia_runtime_error("integer overflow");
        return pia_int((long long)number);
    }
    if (value.tag == P_BOOL) return pia_int(value.bool_value ? 1 : 0);
    if (value.tag == P_STR) {
        long long parsed = 0;
        int range_error = 0;
        if (!pia_parse_int_text(value, &parsed, &range_error))
            pia_runtime_error(range_error ? "integer overflow" : "invalid int");
        return pia_int(parsed);
    }
    pia_fail("to_int type mismatch");
}

/* Fallible counterparts of pia_to_int/pia_to_float for user input:
   identical grammar and range checks (whole string consumed, no
   leading whitespace, finite result), but invalid input yields None
   instead of aborting the process via pia_fail. */
PValue pia_try_parse_int(PValue value) {
    long long parsed = 0;
    int range_error = 0;
    if (value.tag != P_STR) pia_fail("try_parse_int requires str");
    if (!pia_parse_int_text(value, &parsed, &range_error)) return pia_enum_new("None", 0, NULL);
    {
        PValue result = pia_int(parsed);
        return pia_enum_new("Some", 1, &result);
    }
}

PValue pia_try_parse_float(PValue value) {
    double parsed = 0;
    int range_error = 0;
    if (value.tag != P_STR) pia_fail("try_parse_float requires str");
    if (!pia_parse_float_text(value, &parsed, &range_error)) return pia_enum_new("None", 0, NULL);
    {
        PValue result = pia_float(parsed);
        return pia_enum_new("Some", 1, &result);
    }
}

PValue pia_to_float(PValue value) {
    if (value.tag == P_FLOAT) return value;
    if (value.tag == P_INT) return pia_float((double)value.int_value);
    if (value.tag == P_STR) {
        double parsed = 0;
        int range_error = 0;
        if (!pia_parse_float_text(value, &parsed, &range_error))
            pia_runtime_error(range_error ? "float out of range" : "invalid float");
        return pia_float(parsed);
    }
    pia_fail("to_float type mismatch");
}

/* ---- safe serialization (tagged format, schema-validated parse) ---- */

static void pia_serialize_escape(PiaBuf *buffer, const char *data, size_t len) {
    /* The tagged format is UTF-8 text: refuse strings that are not
       valid UTF-8 instead of emitting bytes no parser can read
       back as the same string. */
    for (size_t pos = 0; pos < len;) {
        long long ignored = 0;
        size_t consumed = pia_utf8_decode_one((const unsigned char *)data, len, pos, &ignored);
        if (consumed == 0) pia_fail("cannot serialize invalid UTF-8 string");
        pos += consumed;
    }
    pia_buf_char(buffer, '"');
    for (size_t index = 0; index < len; index++) {
        unsigned char c = (unsigned char)data[index];
        switch (c) {
            case '"': pia_buf_add(buffer, "\\\""); break;
            case '\\': pia_buf_add(buffer, "\\\\"); break;
            case '\n': pia_buf_add(buffer, "\\n"); break;
            case '\r': pia_buf_add(buffer, "\\r"); break;
            case '\t': pia_buf_add(buffer, "\\t"); break;
            case '\b': pia_buf_add(buffer, "\\b"); break;
            case '\f': pia_buf_add(buffer, "\\f"); break;
            default:
                if (c < 0x20) {
                    char scratch[8];
                    snprintf(scratch, sizeof(scratch), "\\u%04x", c);
                    pia_buf_add(buffer, scratch);
                } else {
                    pia_buf_char(buffer, (char)c);
                }
        }
    }
    pia_buf_char(buffer, '"');
}

static void pia_serialize_value_depth(PiaBuf *buffer, PValue value, size_t depth) {
    if (depth > PIA_MAX_VALUE_DEPTH) pia_fail("value nesting too deep to serialize");
    switch (value.tag) {
        case P_UNIT: pia_buf_add(buffer, "u"); return;
        case P_BOOL: pia_buf_add(buffer, value.bool_value ? "b:true" : "b:false"); return;
        case P_INT:
            pia_buf_add(buffer, "i:");
            pia_buf_int(buffer, value.int_value);
            return;
        case P_FLOAT: {
            if (!isfinite(value.float_value)) pia_fail("cannot serialize non-finite float");
            char scratch[64];
            snprintf(scratch, sizeof(scratch), "%.17g", value.float_value);
            pia_buf_add(buffer, "f:");
            pia_buf_add(buffer, scratch);
            return;
        }
        case P_STR:
            pia_buf_add(buffer, "s:");
            pia_serialize_escape(buffer, value.data == NULL ? "" : value.data, value.len);
            return;
        case P_BYTES: {
            static const char hex[] = "0123456789abcdef";
            pia_buf_add(buffer, "y:\"");
            for (size_t index = 0; index < value.len; index++) {
                pia_buf_char(buffer, hex[(value.data[index] >> 4) & 0xf]);
                pia_buf_char(buffer, hex[value.data[index] & 0xf]);
            }
            pia_buf_char(buffer, '"');
            return;
        }
        case P_LIST: {
            if (value.name != NULL && strcmp(value.name, "map") == 0) {
                pia_buf_add(buffer, "{\"$map\":[");
                for (size_t index = 0; index < value.item_count; index++) {
                    if (index) pia_buf_char(buffer, ',');
                    pia_buf_char(buffer, '[');
                    pia_serialize_value_depth(buffer,
                                              value.items[index].item_count > 0 ? value.items[index].items[0]
                                                                                : pia_unit(),
                                              depth + 1);
                    pia_buf_char(buffer, ',');
                    pia_serialize_value_depth(buffer,
                                              value.items[index].item_count > 1 ? value.items[index].items[1]
                                                                                : pia_unit(),
                                              depth + 1);
                    pia_buf_char(buffer, ']');
                }
                pia_buf_add(buffer, "]}");
                return;
            }
            if (value.name != NULL && strcmp(value.name, "set") == 0) {
                pia_buf_add(buffer, "{\"$set\":[");
                for (size_t index = 0; index < value.item_count; index++) {
                    if (index) pia_buf_char(buffer, ',');
                    pia_serialize_value_depth(buffer, value.items[index], depth + 1);
                }
                pia_buf_add(buffer, "]}");
                return;
            }
            pia_buf_char(buffer, '[');
            for (size_t index = 0; index < value.item_count; index++) {
                if (index) pia_buf_char(buffer, ',');
                pia_serialize_value_depth(buffer, value.items[index], depth + 1);
            }
            pia_buf_char(buffer, ']');
            return;
        }
        case P_TUPLE:
            pia_buf_add(buffer, "{\"$tuple\":[");
            for (size_t index = 0; index < value.item_count; index++) {
                if (index) pia_buf_char(buffer, ',');
                pia_serialize_value_depth(buffer, value.items[index], depth + 1);
            }
            pia_buf_add(buffer, "]}");
            return;
        case P_RECORD:
            pia_buf_add(buffer, "{\"$record\":");
            pia_serialize_escape(
                buffer, value.name == NULL ? "" : value.name, strlen(value.name == NULL ? "" : value.name));
            for (size_t index = 0; index < value.item_count; index++) {
                pia_buf_char(buffer, ',');
                pia_serialize_escape(
                    buffer,
                    (value.field_names != NULL && value.field_names[index] != NULL) ? value.field_names[index] : "",
                    strlen((value.field_names != NULL && value.field_names[index] != NULL) ? value.field_names[index]
                                                                                           : ""));
                pia_buf_char(buffer, ':');
                pia_serialize_value_depth(buffer, value.items[index], depth + 1);
            }
            pia_buf_char(buffer, '}');
            return;
        case P_ENUM: {
            /* Always the tagged $enum form: option/result schemas
               accept it too, so user enum cases named Some/None/
               Ok/Err round-trip unambiguously (the legacy
               $some/$none/$ok/$err forms remain parseable). */
            const char *name = value.name == NULL ? "" : value.name;
            pia_buf_add(buffer, "{\"$enum\":");
            pia_serialize_escape(buffer, name, strlen(name));
            pia_buf_add(buffer, ",\"args\":[");
            for (size_t index = 0; index < value.item_count; index++) {
                if (index) pia_buf_char(buffer, ',');
                pia_serialize_value_depth(buffer, value.items[index], depth + 1);
            }
            pia_buf_add(buffer, "]}");
            return;
        }
        default: pia_fail("value cannot be serialized"); return;
    }
}

PValue pia_serialize(PValue value) {
    PiaBuf buffer;
    pia_buf_init(&buffer);
    pia_serialize_value_depth(&buffer, value, 0);
    return pia_str_len(buffer.data == NULL ? "" : buffer.data, buffer.len);
}

typedef struct {
    const char *text;
    size_t len;
    size_t pos;
    int failed;
    size_t depth;
} PiaSerParser;

/* Deserialization is recursive over the (possibly recursive) schema
   type, so hostile input could otherwise nest lists/records until
   the C stack overflows and crashes the process instead of yielding
   the documented `None` for malformed input. */
#define PIA_MAX_DESERIALIZE_DEPTH 256

typedef struct {
    PValue *items;
    size_t count;
    size_t capacity;
} PiaSerItems;

static void pia_ser_items_push(PiaSerItems *list, PValue value) {
    if (list->count == list->capacity) {
        size_t capacity = list->capacity == 0 ? 4 : pia_checked_size_add(list->capacity, list->capacity);
        list->items = (PValue *)pia_xrealloc(list->items, pia_checked_size_mul(sizeof(PValue), capacity));
        list->capacity = capacity;
    }
    list->items[list->count++] = value;
}

static int pia_ser_expect(PiaSerParser *parser, const char *literal) {
    size_t length = strlen(literal);
    if (parser->pos + length > parser->len || memcmp(parser->text + parser->pos, literal, length) != 0) {
        parser->failed = 1;
        return 0;
    }
    parser->pos += length;
    return 1;
}

static int pia_ser_expect_char(PiaSerParser *parser, char c) {
    if (parser->pos >= parser->len || parser->text[parser->pos] != c) {
        parser->failed = 1;
        return 0;
    }
    parser->pos++;
    return 1;
}

static int pia_ser_hex_digit(char c) {
    if (c >= '0' && c <= '9') return c - '0';
    if (c >= 'a' && c <= 'f') return c - 'a' + 10;
    if (c >= 'A' && c <= 'F') return c - 'A' + 10;
    return -1;
}

static void pia_ser_utf8(PiaBuf *buffer, unsigned int codepoint) {
    if (codepoint < 0x80) {
        pia_buf_char(buffer, (char)codepoint);
    } else if (codepoint < 0x800) {
        pia_buf_char(buffer, (char)(0xc0 | (codepoint >> 6)));
        pia_buf_char(buffer, (char)(0x80 | (codepoint & 0x3f)));
    } else if (codepoint < 0x10000) {
        pia_buf_char(buffer, (char)(0xe0 | (codepoint >> 12)));
        pia_buf_char(buffer, (char)(0x80 | ((codepoint >> 6) & 0x3f)));
        pia_buf_char(buffer, (char)(0x80 | (codepoint & 0x3f)));
    } else {
        pia_buf_char(buffer, (char)(0xf0 | (codepoint >> 18)));
        pia_buf_char(buffer, (char)(0x80 | ((codepoint >> 12) & 0x3f)));
        pia_buf_char(buffer, (char)(0x80 | ((codepoint >> 6) & 0x3f)));
        pia_buf_char(buffer, (char)(0x80 | (codepoint & 0x3f)));
    }
}

static int pia_ser_parse_hex4(PiaSerParser *parser, unsigned int *out) {
    if (parser->pos + 4 > parser->len) {
        parser->failed = 1;
        return 0;
    }
    unsigned int value = 0;
    for (int index = 0; index < 4; index++) {
        int digit = pia_ser_hex_digit(parser->text[parser->pos + (size_t)index]);
        if (digit < 0) {
            parser->failed = 1;
            return 0;
        }
        value = value * 16 + (unsigned int)digit;
    }
    parser->pos += 4;
    *out = value;
    return 1;
}

/* Parses a JSON string (opening quote expected) into a fresh buffer
   owned by caller through PiaBuf; NULL data on failure is signaled
   by parser->failed. */
static void pia_ser_parse_json_string(PiaSerParser *parser, PiaBuf *out) {
    pia_buf_init(out);
    if (!pia_ser_expect_char(parser, '"')) return;
    while (parser->pos < parser->len) {
        char c = parser->text[parser->pos++];
        if (c == '"') {
            for (size_t pos = 0; pos < out->len;) {
                long long ignored = 0;
                size_t consumed = pia_utf8_decode_one(
                    (const unsigned char *)(out->data == NULL ? "" : out->data), out->len, pos, &ignored);
                if (consumed == 0) {
                    parser->failed = 1;
                    return;
                }
                pos += consumed;
            }
            return;
        }
        if (c == '\\') {
            if (parser->pos >= parser->len) {
                parser->failed = 1;
                return;
            }
            char escape = parser->text[parser->pos++];
            switch (escape) {
                case '"': pia_buf_char(out, '"'); break;
                case '\\': pia_buf_char(out, '\\'); break;
                case '/': pia_buf_char(out, '/'); break;
                case 'b': pia_buf_char(out, '\b'); break;
                case 'f': pia_buf_char(out, '\f'); break;
                case 'n': pia_buf_char(out, '\n'); break;
                case 'r': pia_buf_char(out, '\r'); break;
                case 't': pia_buf_char(out, '\t'); break;
                case 'u': {
                    unsigned int codepoint = 0;
                    if (!pia_ser_parse_hex4(parser, &codepoint)) return;
                    if (codepoint >= 0xd800 && codepoint <= 0xdbff) {
                        if (parser->pos + 1 >= parser->len || parser->text[parser->pos] != '\\' ||
                            parser->text[parser->pos + 1] != 'u') {
                            parser->failed = 1;
                            return;
                        }
                        parser->pos += 2;
                        unsigned int low = 0;
                        if (!pia_ser_parse_hex4(parser, &low)) return;
                        if (low < 0xdc00 || low > 0xdfff) {
                            parser->failed = 1;
                            return;
                        }
                        codepoint = 0x10000 + ((codepoint - 0xd800) << 10) + (low - 0xdc00);
                    } else if (codepoint >= 0xdc00 && codepoint <= 0xdfff) {
                        parser->failed = 1;
                        return;
                    }
                    pia_ser_utf8(out, codepoint);
                    break;
                }
                default: parser->failed = 1; return;
            }
        } else if ((unsigned char)c < 0x20) {
            parser->failed = 1;
            return;
        } else {
            pia_buf_char(out, c);
        }
    }
    parser->failed = 1;
}

static int pia_ser_str_matches(PValue schema, const char *text) {
    size_t length = strlen(text);
    return schema.tag == P_STR && schema.len == length && (length == 0 || memcmp(schema.data, text, length) == 0);
}

static PValue pia_ser_parse_typed(PiaSerParser *parser, PValue schema);

static PValue pia_ser_parse_list_like(PiaSerParser *parser, PValue element_schema, int kind) {
    /* kind: 0=list, 1=set ({...} wrapper already consumed by caller conventions below) */
    PiaSerItems items;
    memset(&items, 0, sizeof(items));
    if (!pia_ser_expect_char(parser, '[')) return pia_unit();
    if (parser->pos < parser->len && parser->text[parser->pos] == ']') {
        parser->pos++;
    } else {
        for (;;) {
            pia_ser_items_push(&items, pia_ser_parse_typed(parser, element_schema));
            if (parser->failed) return pia_unit();
            if (parser->pos < parser->len && parser->text[parser->pos] == ',') {
                parser->pos++;
                continue;
            }
            break;
        }
        if (!pia_ser_expect_char(parser, ']')) return pia_unit();
    }
    if (kind == 1) return pia_set_new(items.count, items.items);
    if (kind == 2) return pia_array_new(items.count, items.items);
    return pia_list(items.count, items.items);
}

/* Try parsing the $enum form for one expected case name. Returns 1
   on success (out set), 0 when the input is a different form
   (position and failure flag restored). Payload parse errors after
   the case name matched leave parser->failed set. */
static int pia_ser_try_enum_form(
    PiaSerParser *parser, const char *case_name, PValue payload_schema, size_t payload_count, PValue *out) {
    size_t saved = parser->pos;
    if (!pia_ser_expect(parser, "{\"$enum\":")) {
        parser->failed = 0;
        parser->pos = saved;
        return 0;
    }
    PiaBuf name;
    pia_ser_parse_json_string(parser, &name);
    if (parser->failed || name.len != strlen(case_name) || (name.len && memcmp(name.data, case_name, name.len) != 0)) {
        parser->failed = 0;
        parser->pos = saved;
        return 0;
    }
    if (!pia_ser_expect(parser, ",\"args\":[")) return 0;
    PiaSerItems items;
    memset(&items, 0, sizeof(items));
    for (size_t index = 0; index < payload_count; index++) {
        if (index && !pia_ser_expect_char(parser, ',')) return 0;
        pia_ser_items_push(&items, pia_ser_parse_typed(parser, payload_schema));
        if (parser->failed) return 0;
    }
    if (!pia_ser_expect(parser, "]}")) return 0;
    *out = pia_enum_new(case_name, items.count, items.items);
    return 1;
}

/* Parses the decimal integer token after an "i:" prefix already
   consumed by the caller. Returns 0 (parser->failed set) on any
   malformed or out-of-int64-range input. */
static int pia_ser_parse_int_token(PiaSerParser *parser, long long *out) {
    int negative = 0;
    if (parser->pos < parser->len && parser->text[parser->pos] == '-') {
        negative = 1;
        parser->pos++;
    }
    if (parser->pos >= parser->len || parser->text[parser->pos] < '0' || parser->text[parser->pos] > '9') {
        parser->failed = 1;
        return 0;
    }
    unsigned long long magnitude = 0;
    while (parser->pos < parser->len && parser->text[parser->pos] >= '0' && parser->text[parser->pos] <= '9') {
        unsigned int digit = (unsigned int)(parser->text[parser->pos] - '0');
        if (magnitude > (18446744073709551615ULL - digit) / 10ULL) {
            parser->failed = 1;
            return 0;
        }
        magnitude = magnitude * 10ULL + digit;
        parser->pos++;
    }
    unsigned long long limit = negative ? 9223372036854775808ULL : 9223372036854775807ULL;
    if (magnitude > limit) {
        parser->failed = 1;
        return 0;
    }
    *out = negative ? (long long)(0ULL - magnitude) : (long long)magnitude;
    return 1;
}

static PValue pia_ser_parse_typed_inner(PiaSerParser *parser, PValue schema) {
    if (parser->failed) return pia_unit();
    if (schema.tag == P_STR) {
        if (pia_ser_str_matches(schema, "unit")) {
            if (!pia_ser_expect(parser, "u")) return pia_unit();
            return pia_unit();
        }
        if (pia_ser_str_matches(schema, "bool")) {
            if (pia_ser_expect(parser, "b:true")) return pia_bool(1);
            parser->failed = 0;
            if (pia_ser_expect(parser, "b:false")) return pia_bool(0);
            return pia_unit();
        }
        if (pia_ser_str_matches(schema, "int")) {
            if (!pia_ser_expect(parser, "i:")) return pia_unit();
            long long parsed = 0;
            if (!pia_ser_parse_int_token(parser, &parsed)) return pia_unit();
            return pia_int(parsed);
        }
        if (pia_ser_str_matches(schema, "char")) {
            /* char is carried as a P_INT codepoint, like int, but
               must be a valid Unicode scalar. */
            if (!pia_ser_expect(parser, "i:")) return pia_unit();
            long long parsed = 0;
            if (!pia_ser_parse_int_token(parser, &parsed)) return pia_unit();
            if (!pia_char_scalar_ok(parsed)) {
                parser->failed = 1;
                return pia_unit();
            }
            return pia_int(parsed);
        }
        if (pia_ser_str_matches(schema, "float")) {
            if (!pia_ser_expect(parser, "f:")) return pia_unit();
            size_t start = parser->pos;
            while (parser->pos < parser->len) {
                char c = parser->text[parser->pos];
                if ((c >= '0' && c <= '9') || c == '.' || c == 'e' || c == 'E' || c == '+' || c == '-')
                    parser->pos++;
                else
                    break;
            }
            size_t length = parser->pos - start;
            if (length == 0) {
                parser->failed = 1;
                return pia_unit();
            }
            char *copy = (char *)pia_xmalloc(length + 1);
            memcpy(copy, parser->text + start, length);
            copy[length] = '\0';
            char *end = NULL;
            double value = strtod(copy, &end);
            int ok = end != NULL && *end == '\0';
            pia_gc_free(copy);
            if (!ok || !isfinite(value)) {
                parser->failed = 1;
                return pia_unit();
            }
            return pia_float(value);
        }
        if (pia_ser_str_matches(schema, "str")) {
            if (!pia_ser_expect(parser, "s:")) return pia_unit();
            PiaBuf buffer;
            pia_ser_parse_json_string(parser, &buffer);
            if (parser->failed) return pia_unit();
            return pia_str_len(buffer.data == NULL ? "" : buffer.data, buffer.len);
        }
        if (pia_ser_str_matches(schema, "bytes")) {
            if (!pia_ser_expect(parser, "y:\"")) return pia_unit();
            PiaBuf buffer;
            pia_buf_init(&buffer);
            int previous = -1;
            while (parser->pos < parser->len && parser->text[parser->pos] != '"') {
                int digit = pia_ser_hex_digit(parser->text[parser->pos++]);
                if (digit < 0) {
                    parser->failed = 1;
                    return pia_unit();
                }
                if (previous < 0)
                    previous = digit;
                else {
                    pia_buf_char(&buffer, (char)(previous * 16 + digit));
                    previous = -1;
                }
            }
            if (previous >= 0 || !pia_ser_expect_char(parser, '"')) {
                parser->failed = 1;
                return pia_unit();
            }
            return pia_bytes_len(buffer.data == NULL ? "" : buffer.data, buffer.len);
        }
        parser->failed = 1;
        return pia_unit();
    }
    if (schema.tag == P_LIST && schema.item_count >= 1 && schema.items[0].tag == P_STR) {
        PValue tag = schema.items[0];
        if (pia_ser_str_matches(tag, "list") && schema.item_count == 2)
            return pia_ser_parse_list_like(parser, schema.items[1], 0);
        if (pia_ser_str_matches(tag, "array") && schema.item_count == 2)
            return pia_ser_parse_list_like(parser, schema.items[1], 2);
        if (pia_ser_str_matches(tag, "set") && schema.item_count == 2) {
            if (!pia_ser_expect(parser, "{\"$set\":")) return pia_unit();
            PValue result = pia_ser_parse_list_like(parser, schema.items[1], 1);
            if (parser->failed) return pia_unit();
            if (!pia_ser_expect(parser, "}")) return pia_unit();
            return result;
        }
        if (pia_ser_str_matches(tag, "map") && schema.item_count == 3) {
            if (!pia_ser_expect(parser, "{\"$map\":[")) return pia_unit();
            PiaSerItems flat;
            memset(&flat, 0, sizeof(flat));
            size_t pairs = 0;
            if (parser->pos < parser->len && parser->text[parser->pos] == ']') {
                parser->pos++;
            } else {
                for (;;) {
                    if (!pia_ser_expect_char(parser, '[')) return pia_unit();
                    pia_ser_items_push(&flat, pia_ser_parse_typed(parser, schema.items[1]));
                    if (parser->failed) return pia_unit();
                    if (!pia_ser_expect_char(parser, ',')) return pia_unit();
                    pia_ser_items_push(&flat, pia_ser_parse_typed(parser, schema.items[2]));
                    if (parser->failed) return pia_unit();
                    if (!pia_ser_expect_char(parser, ']')) return pia_unit();
                    pairs++;
                    if (parser->pos < parser->len && parser->text[parser->pos] == ',') {
                        parser->pos++;
                        continue;
                    }
                    break;
                }
                if (!pia_ser_expect_char(parser, ']')) return pia_unit();
            }
            if (!pia_ser_expect(parser, "}")) return pia_unit();
            return pia_map_new(pairs, flat.items);
        }
        if (pia_ser_str_matches(tag, "tuple") && schema.item_count == 2 && schema.items[1].tag == P_LIST) {
            if (!pia_ser_expect(parser, "{\"$tuple\":[")) return pia_unit();
            PiaSerItems items;
            memset(&items, 0, sizeof(items));
            PValue schemas = schema.items[1];
            for (size_t index = 0; index < schemas.item_count; index++) {
                if (index && !pia_ser_expect_char(parser, ',')) return pia_unit();
                pia_ser_items_push(&items, pia_ser_parse_typed(parser, schemas.items[index]));
                if (parser->failed) return pia_unit();
            }
            if (!pia_ser_expect(parser, "]}")) return pia_unit();
            return pia_tuple(items.count, items.items);
        }
        if (pia_ser_str_matches(tag, "option") && schema.item_count == 2) {
            size_t saved = parser->pos;
            if (pia_ser_expect(parser, "{\"$some\":")) {
                PValue inner = pia_ser_parse_typed(parser, schema.items[1]);
                if (parser->failed) return pia_unit();
                if (!pia_ser_expect(parser, "}")) return pia_unit();
                return pia_enum_new("Some", 1, &inner);
            }
            parser->failed = 0;
            parser->pos = saved;
            {
                PValue value;
                if (pia_ser_try_enum_form(parser, "Some", schema.items[1], 1, &value)) return value;
                if (parser->failed) return pia_unit();
            }
            if (pia_ser_expect(parser, "{\"$none\":0}")) return pia_enum_new("None", 0, NULL);
            parser->failed = 0;
            parser->pos = saved;
            {
                PValue value;
                if (pia_ser_try_enum_form(parser, "None", pia_unit(), 0, &value)) return value;
            }
            return pia_unit();
        }
        if (pia_ser_str_matches(tag, "result") && schema.item_count == 3) {
            size_t saved = parser->pos;
            if (pia_ser_expect(parser, "{\"$ok\":")) {
                PValue inner = pia_ser_parse_typed(parser, schema.items[1]);
                if (parser->failed) return pia_unit();
                if (!pia_ser_expect(parser, "}")) return pia_unit();
                return pia_enum_new("Ok", 1, &inner);
            }
            parser->failed = 0;
            parser->pos = saved;
            {
                PValue value;
                if (pia_ser_try_enum_form(parser, "Ok", schema.items[1], 1, &value)) return value;
                if (parser->failed) return pia_unit();
            }
            if (pia_ser_expect(parser, "{\"$err\":")) {
                PValue inner = pia_ser_parse_typed(parser, schema.items[2]);
                if (parser->failed) return pia_unit();
                if (!pia_ser_expect(parser, "}")) return pia_unit();
                return pia_enum_new("Err", 1, &inner);
            }
            parser->failed = 0;
            parser->pos = saved;
            {
                PValue value;
                if (pia_ser_try_enum_form(parser, "Err", schema.items[2], 1, &value)) return value;
            }
            return pia_unit();
        }
        if (pia_ser_str_matches(tag, "record") && schema.item_count == 3 && schema.items[2].tag == P_LIST) {
            if (!pia_ser_expect(parser, "{\"$record\":")) return pia_unit();
            PiaBuf name;
            pia_ser_parse_json_string(parser, &name);
            if (parser->failed) return pia_unit();
            PValue expected_name = schema.items[1];
            if (expected_name.tag != P_STR || name.len != expected_name.len ||
                (name.len && memcmp(name.data, expected_name.data, name.len) != 0)) {
                parser->failed = 1;
                return pia_unit();
            }
            PValue fields = schema.items[2];
            char **field_names = (char **)pia_xmalloc(
                pia_checked_size_mul(sizeof(char *), fields.item_count == 0 ? 1 : fields.item_count));
            PiaSerItems items;
            memset(&items, 0, sizeof(items));
            for (size_t index = 0; index < fields.item_count; index++) {
                PValue field = fields.items[index];
                if (field.tag != P_LIST || field.item_count != 2) {
                    parser->failed = 1;
                    return pia_unit();
                }
                if (!pia_ser_expect_char(parser, ',')) return pia_unit();
                PiaBuf key;
                pia_ser_parse_json_string(parser, &key);
                if (parser->failed) return pia_unit();
                PValue expected_key = field.items[0];
                if (expected_key.tag != P_STR || key.len != expected_key.len ||
                    (key.len && memcmp(key.data, expected_key.data, key.len) != 0)) {
                    parser->failed = 1;
                    return pia_unit();
                }
                if (!pia_ser_expect_char(parser, ':')) return pia_unit();
                field_names[index] = pia_copy_len(expected_key.data == NULL ? "" : expected_key.data, expected_key.len);
                pia_ser_items_push(&items, pia_ser_parse_typed(parser, field.items[1]));
                if (parser->failed) return pia_unit();
            }
            if (!pia_ser_expect(parser, "}")) return pia_unit();
            PValue result = pia_record_new(expected_name.data, items.count, (const char **)field_names, items.items);
            return result;
        }
        if (pia_ser_str_matches(tag, "enum") && schema.item_count == 2 && schema.items[1].tag == P_LIST) {
            if (!pia_ser_expect(parser, "{\"$enum\":")) return pia_unit();
            PiaBuf case_name;
            pia_ser_parse_json_string(parser, &case_name);
            if (parser->failed) return pia_unit();
            PValue cases = schema.items[1];
            PValue chosen;
            int found = 0;
            memset(&chosen, 0, sizeof(chosen));
            for (size_t index = 0; index < cases.item_count; index++) {
                PValue candidate = cases.items[index];
                if (candidate.tag == P_LIST && candidate.item_count == 2 && candidate.items[0].tag == P_STR &&
                    candidate.items[0].len == case_name.len &&
                    (case_name.len == 0 || memcmp(candidate.items[0].data, case_name.data, case_name.len) == 0)) {
                    chosen = candidate;
                    found = 1;
                    break;
                }
            }
            if (!found) {
                parser->failed = 1;
                return pia_unit();
            }
            if (!pia_ser_expect(parser, ",\"args\":[")) return pia_unit();
            PValue payloads = chosen.items[1];
            PiaSerItems items;
            memset(&items, 0, sizeof(items));
            for (size_t index = 0; index < payloads.item_count; index++) {
                if (index && !pia_ser_expect_char(parser, ',')) return pia_unit();
                pia_ser_items_push(&items, pia_ser_parse_typed(parser, payloads.items[index]));
                if (parser->failed) return pia_unit();
            }
            if (!pia_ser_expect(parser, "]}")) return pia_unit();
            return pia_enum_new(case_name.data == NULL ? "" : case_name.data, items.count, items.items);
        }
    }
    parser->failed = 1;
    return pia_unit();
}

static PValue pia_ser_parse_typed(PiaSerParser *parser, PValue schema) {
    if (parser->depth >= PIA_MAX_DESERIALIZE_DEPTH) {
        parser->failed = 1;
        return pia_unit();
    }
    parser->depth++;
    PValue value = pia_ser_parse_typed_inner(parser, schema);
    parser->depth--;
    return value;
}

PValue pia_deserialize_with_schema(PValue text, PValue schema) {
    if (text.tag != P_STR) return pia_enum_new("None", 0, NULL);
    PiaSerParser parser;
    parser.text = text.data == NULL ? "" : text.data;
    parser.len = text.len;
    parser.pos = 0;
    parser.failed = 0;
    parser.depth = 0;
    PValue value = pia_ser_parse_typed(&parser, schema);
    while (parser.pos < parser.len && (parser.text[parser.pos] == ' ' || parser.text[parser.pos] == '\t' ||
                                       parser.text[parser.pos] == '\n' || parser.text[parser.pos] == '\r'))
        parser.pos++;
    if (parser.failed || parser.pos != parser.len) return pia_enum_new("None", 0, NULL);
    return pia_enum_new("Some", 1, &value);
}
