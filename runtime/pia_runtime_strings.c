#include "pia_runtime.h"
#include "pia_runtime_internal.h"

void pia_buf_init(PiaBuf *buffer) { buffer->data = NULL; buffer->len = 0; buffer->capacity = 0; }

void pia_buf_grow(PiaBuf *buffer, size_t extra) {
    size_t needed = pia_checked_size_add(buffer->len, pia_checked_size_add(extra, 1));
    if (needed <= buffer->capacity) return;
    size_t capacity = buffer->capacity == 0 ? 32 : buffer->capacity;
    while (capacity < needed) {
        if (capacity > SIZE_MAX / 2) { capacity = needed; break; }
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

static void pia_render(PiaBuf *buffer, PValue value) {
    switch (value.tag) {
        case P_UNIT: pia_buf_add(buffer, "unit"); return;
        case P_DICTIONARY: pia_buf_add(buffer, "<dictionary>"); return;
        case P_FUNCTION: pia_buf_add(buffer, "<function>"); return;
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
                    pia_render(buffer, value.items[index].items[0]);
                    pia_buf_add(buffer, ": ");
                    pia_render(buffer, value.items[index].items[1]);
                }
                pia_buf_char(buffer, '}');
                return;
            }
            if (value.name != NULL && strcmp(value.name, "set") == 0) {
                pia_buf_char(buffer, '{');
                for (size_t index = 0; index < value.item_count; index++) { if (index) pia_buf_add(buffer, ", "); pia_render(buffer, value.items[index]); }
                pia_buf_char(buffer, '}');
                return;
            }
            pia_buf_char(buffer, '[');
            for (size_t index = 0; index < value.item_count; index++) { if (index) pia_buf_add(buffer, ", "); pia_render(buffer, value.items[index]); }
            pia_buf_char(buffer, ']');
            return;
        case P_TUPLE:
            pia_buf_char(buffer, '(');
            for (size_t index = 0; index < value.item_count; index++) { if (index) pia_buf_add(buffer, ", "); pia_render(buffer, value.items[index]); }
            pia_buf_char(buffer, ')');
            return;
        case P_RECORD:
            pia_buf_add(buffer, value.name); pia_buf_char(buffer, '(');
            for (size_t index = 0; index < value.item_count; index++) {
                if (index) pia_buf_add(buffer, ", ");
                pia_buf_add(buffer, value.field_names[index]); pia_buf_char(buffer, '='); pia_render(buffer, value.items[index]);
            }
            pia_buf_char(buffer, ')');
            return;
        case P_ENUM:
        case P_EXCEPTION:
            pia_buf_add(buffer, value.name);
            if (value.item_count != 0) {
                pia_buf_char(buffer, '(');
                for (size_t index = 0; index < value.item_count; index++) { if (index) pia_buf_add(buffer, ", "); pia_render(buffer, value.items[index]); }
                pia_buf_char(buffer, ')');
            }
            return;
    }
}

PValue pia_to_str(PValue value) {
    if (value.tag == P_STR) return value;
    PiaBuf buffer; pia_buf_init(&buffer); pia_render(&buffer, value);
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


PValue pia_trim(PValue value) {
    if (value.tag != P_STR) pia_fail("trim requires str");
    size_t start = 0;
    size_t end = value.len;
    while (start < end) {
        unsigned char c = (unsigned char)value.data[start];
        if (c != ' ' && c != '\t' && c != '\n' && c != '\r' && c != '\v' && c != '\f') break;
        start++;
    }
    while (end > start) {
        unsigned char c = (unsigned char)value.data[end - 1];
        if (c != ' ' && c != '\t' && c != '\n' && c != '\r' && c != '\v' && c != '\f') break;
        end--;
    }
    return pia_str_len(value.data + start, end - start);
}

PValue pia_lower(PValue value) {
    if (value.tag != P_STR) pia_fail("lower requires str");
    if (value.len == SIZE_MAX) pia_fail("string too large");
    char *output = (char *)pia_xmalloc(pia_checked_size_add(value.len, 1));
    for (size_t index = 0; index < value.len; index++) {
        unsigned char c = (unsigned char)value.data[index];
        output[index] = (char)(c >= 'A' && c <= 'Z' ? c + ('a' - 'A') : c);
    }
    output[value.len] = '\0';
    PValue result = pia_make(P_STR); result.data = output; result.len = value.len; return result;
}

PValue pia_upper(PValue value) {
    if (value.tag != P_STR) pia_fail("upper requires str");
    if (value.len == SIZE_MAX) pia_fail("string too large");
    char *output = (char *)pia_xmalloc(pia_checked_size_add(value.len, 1));
    for (size_t index = 0; index < value.len; index++) {
        unsigned char c = (unsigned char)value.data[index];
        output[index] = (char)(c >= 'a' && c <= 'z' ? c - ('a' - 'A') : c);
    }
    output[value.len] = '\0';
    PValue result = pia_make(P_STR); result.data = output; result.len = value.len; return result;
}

PValue pia_ends_with(PValue value, PValue suffix) {
    if (value.tag != P_STR || suffix.tag != P_STR) pia_fail("ends_with requires str");
    return pia_bool(suffix.len <= value.len && (suffix.len == 0 || memcmp(value.data + value.len - suffix.len, suffix.data, suffix.len) == 0));
}

PValue pia_replace(PValue value, PValue before, PValue after) {
    if (value.tag != P_STR || before.tag != P_STR || after.tag != P_STR) pia_fail("replace requires str");
    if (before.len == 0) pia_fail("replace separator must not be empty");
    PiaBuf output; pia_buf_init(&output);
    size_t offset = 0;
    while (offset < value.len) {
        if (before.len <= value.len - offset && memcmp(value.data + offset, before.data, before.len) == 0) {
            pia_buf_add_len(&output, after.data, after.len);
            offset += before.len;
        } else {
            pia_buf_char(&output, value.data[offset]);
            offset++;
        }
    }
    return pia_buf_to_str(&output);
}

PValue pia_split(PValue value, PValue separator) {
    if (value.tag != P_STR || separator.tag != P_STR) pia_fail("split requires str");
    if (separator.len == 0) pia_fail("split separator must not be empty");
    size_t count = 1;
    size_t scan = 0;
    while (separator.len <= value.len - scan) {
        if (memcmp(value.data + scan, separator.data, separator.len) == 0) { count++; scan += separator.len; }
        else scan++;
    }
    PValue *pieces = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
    size_t start = 0;
    size_t piece = 0;
    scan = 0;
    while (separator.len <= value.len - scan) {
        if (memcmp(value.data + scan, separator.data, separator.len) == 0) {
            pieces[piece++] = pia_str_len(value.data + start, scan - start);
            scan += separator.len;
            start = scan;
        } else scan++;
    }
    pieces[piece] = pia_str_len(value.data + start, value.len - start);
    return pia_list(count, pieces);
}

PValue pia_join(PValue values, PValue separator) {
    if (values.tag != P_LIST || separator.tag != P_STR) pia_fail("join requires list[str], str");
    size_t output_len = 0;
    for (size_t index = 0; index < values.item_count; index++) {
        if (values.items[index].tag != P_STR) pia_fail("join list items must be str");
        size_t item_len = values.items[index].len;
        if (item_len > SIZE_MAX - output_len) pia_fail("string too large");
        output_len += item_len;
    }
    if (values.item_count > 1) {
        size_t separator_total = separator.len;
        if (separator_total > SIZE_MAX / (values.item_count - 1)) pia_fail("string too large");
        separator_total *= values.item_count - 1;
        if (separator_total > SIZE_MAX - output_len) pia_fail("string too large");
        output_len += separator_total;
    }
    if (output_len == SIZE_MAX) pia_fail("string too large");
    char *output = (char *)pia_xmalloc(pia_checked_size_add(output_len, 1));
    size_t written = 0;
    for (size_t index = 0; index < values.item_count; index++) {
        if (index != 0 && separator.len != 0) { memcpy(output + written, separator.data, separator.len); written += separator.len; }
        PValue item = values.items[index];
        if (item.len != 0) { memcpy(output + written, item.data, item.len); written += item.len; }
    }
    output[written] = '\0';
    PValue result = pia_make(P_STR); result.data = output; result.len = output_len; return result;
}

PValue pia_starts_with(PValue value, PValue prefix) {
    if (value.tag != P_STR || prefix.tag != P_STR) pia_fail("starts_with requires str");
    return pia_bool(prefix.len <= value.len && (prefix.len == 0 || memcmp(value.data, prefix.data, prefix.len) == 0));
}

PValue pia_in(PValue needle, PValue haystack) {
    if (haystack.tag == P_LIST && haystack.name != NULL && strcmp(haystack.name, "map") == 0)
        return pia_bool(pia_map_contains(haystack, needle));
    if (haystack.tag == P_LIST) {
        for (size_t index = 0; index < haystack.item_count; index++) if (pia_equal(needle, haystack.items[index])) return pia_bool(1);
        return pia_bool(0);
    }
    if (haystack.tag == P_STR && needle.tag == P_STR) {
        if (needle.len == 0) return pia_bool(1);
        if (needle.len > haystack.len) return pia_bool(0);
        for (size_t index = 0; index + needle.len <= haystack.len; index++) if (memcmp(haystack.data + index, needle.data, needle.len) == 0) return pia_bool(1);
        return pia_bool(0);
    }
    pia_fail("`in` requires list or str");
    return pia_bool(0);
}

PValue pia_to_int(PValue value) {
    if (value.tag == P_INT) return value;
    if (value.tag == P_FLOAT) {
        double number = value.float_value;
        double lower = (double)LLONG_MIN;
        if (!isfinite(number) || number < lower || number >= -lower) pia_fail("integer overflow");
        return pia_int((long long)number);
    }
    if (value.tag == P_BOOL) return pia_int(value.bool_value ? 1 : 0);
    if (value.tag == P_STR) {
        char *end = NULL;
        errno = 0;
        long long parsed = strtoll(value.data, &end, 10);
        if (errno == ERANGE) pia_fail("integer overflow");
        if (value.len == 0) pia_fail("invalid int");
        if (value.data[0] == ' ' || value.data[0] == '\t' || value.data[0] == '\n' || value.data[0] == '\r' || value.data[0] == '\v' || value.data[0] == '\f') pia_fail("invalid int");
        if (end == value.data || end == NULL || (size_t)(end - value.data) != value.len) pia_fail("invalid int");
        return pia_int(parsed);
    }
    pia_fail("to_int type mismatch"); return pia_unit();
}

PValue pia_to_float(PValue value) {
    if (value.tag == P_FLOAT) return value;
    if (value.tag == P_INT) return pia_float((double)value.int_value);
    if (value.tag == P_STR) {
        char *end = NULL;
        errno = 0;
        double parsed = strtod(value.data, &end);
        if (errno == ERANGE) pia_fail("float out of range");
        if (!isfinite(parsed)) pia_fail("float out of range");
        if (value.len == 0) pia_fail("invalid float");
        if (value.data[0] == ' ' || value.data[0] == '\t' || value.data[0] == '\n' || value.data[0] == '\r' || value.data[0] == '\v' || value.data[0] == '\f') pia_fail("invalid float");
        if (end == value.data || end == NULL || (size_t)(end - value.data) != value.len) pia_fail("invalid float");
        return pia_float(parsed);
    }
    pia_fail("to_float type mismatch"); return pia_unit();
}

