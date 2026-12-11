let source =
  {c|
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <limits.h>
#include <errno.h>
#include <math.h>
#include <setjmp.h>

typedef enum { P_UNIT, P_BOOL, P_INT, P_FLOAT, P_STR, P_BYTES, P_LIST, P_TUPLE, P_RECORD, P_ENUM, P_EXCEPTION, P_FUNCTION, P_DICTIONARY } PiaTag;

typedef struct PValue PValue;
typedef PValue (*PFn)(PValue *, void *);
typedef struct PiaDict PiaDict;

struct PiaDict {
    char *key;
    char *rendered_type_args;
    char **concrete_dispatch_targets;
    size_t concrete_dispatch_count;
    char **associated_type_names;
    char **associated_type_mappings;
    size_t associated_type_count;
    PiaDict **nested;
    size_t nested_count;
};

struct PValue {
    PiaTag tag;
    int bool_value;
    long long int_value;
    double float_value;
    char *data;
    size_t len;
    PValue *items;
    size_t item_count;
    char *name;
    char **field_names;
    PFn function_value;
    void *function_env;
    PiaDict *dictionary_value;
};

typedef struct PiaExnFrame PiaExnFrame;
struct PiaExnFrame {
    jmp_buf env;
    PiaExnFrame *prev;
    volatile PValue value;
};

typedef struct {
    char *data;
    size_t len;
    size_t capacity;
} PiaBuf;

static void pia_fail(const char *message) {
    fprintf(stderr, "pia runtime error: %s\n", message);
    exit(1);
}

static void pia_fail2(const char *message, const char *detail) {
    fprintf(stderr, "pia runtime error: %s: %s\n", message, detail);
    exit(1);
}

static size_t pia_checked_size_add(size_t left, size_t right) {
    if (left > SIZE_MAX - right) pia_fail("allocation size overflow");
    return left + right;
}

static size_t pia_checked_size_mul(size_t left, size_t right) {
    if (left != 0 && right > SIZE_MAX / left) pia_fail("allocation size overflow");
    return left * right;
}

static void *pia_xmalloc(size_t size) {
    void *memory = malloc(size == 0 ? 1 : size);
    if (!memory) pia_fail("out of memory");
    return memory;
}

static void *pia_xrealloc(void *pointer, size_t size) {
    void *memory = realloc(pointer, size == 0 ? 1 : size);
    if (!memory) pia_fail("out of memory");
    return memory;
}

static char *pia_copy_len(const char *data, size_t len) {
    char *copy = (char *)pia_xmalloc(pia_checked_size_add(len, 1));
    if (len != 0) memcpy(copy, data, len);
    copy[len] = '\0';
    return copy;
}

static char *pia_copy(const char *data) { return pia_copy_len(data, strlen(data)); }

static PValue pia_make(PiaTag tag) {
    PValue value;
    memset(&value, 0, sizeof(value));
    value.tag = tag;
    return value;
}


static PiaDict *pia_dictionary_new(void) {
    PiaDict *dictionary = (PiaDict *)pia_xmalloc(sizeof(PiaDict));
    memset(dictionary, 0, sizeof(*dictionary));
    dictionary->key = pia_copy("");
    dictionary->rendered_type_args = pia_copy("");
    return dictionary;
}

static PValue pia_dictionary_from_dispatch_name(const char *dispatch_name) {
    PValue value = pia_make(P_DICTIONARY);
    PiaDict *dictionary = pia_dictionary_new();
    dictionary->key = pia_copy(dispatch_name);
    dictionary->concrete_dispatch_targets = (char **)pia_xmalloc(sizeof(char *));
    dictionary->concrete_dispatch_targets[0] = pia_copy(dispatch_name);
    dictionary->concrete_dispatch_count = 1;
    value.dictionary_value = dictionary;
    return value;
}

static int pia_dictionary_has_target(PValue dictionary, const char *target);

static void pia_dictionary_set_key(PValue dictionary, const char *key) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || key == NULL) return;
    dictionary.dictionary_value->key = pia_copy(key);
}

static void pia_dictionary_add_target(PValue dictionary, const char *target) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || target == NULL || pia_dictionary_has_target(dictionary, target))
        return;
    PiaDict *value = dictionary.dictionary_value;
    size_t next = value->concrete_dispatch_count;
    char **previous = value->concrete_dispatch_targets;
    value->concrete_dispatch_targets = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), next + 1));
    if (next != 0) memcpy(value->concrete_dispatch_targets, previous, pia_checked_size_mul(sizeof(char *), next));
    value->concrete_dispatch_targets[next] = pia_copy(target);
    value->concrete_dispatch_count = next + 1;
}

static void pia_dictionary_set_rendered_type_args(PValue dictionary, const char *rendered_type_args) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || rendered_type_args == NULL) return;
    dictionary.dictionary_value->rendered_type_args = pia_copy(rendered_type_args);
}

static void pia_dictionary_add_associated_type(PValue dictionary, const char *name, const char *type) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || name == NULL || type == NULL) return;
    PiaDict *value = dictionary.dictionary_value;
    size_t next = value->associated_type_count;
    char **previous_names = value->associated_type_names;
    char **previous_mappings = value->associated_type_mappings;
    value->associated_type_names = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), next + 1));
    value->associated_type_mappings = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), next + 1));
    if (next != 0) {
        memcpy(value->associated_type_names, previous_names, pia_checked_size_mul(sizeof(char *), next));
        memcpy(value->associated_type_mappings, previous_mappings, pia_checked_size_mul(sizeof(char *), next));
    }
    value->associated_type_names[next] = pia_copy(name);
    value->associated_type_mappings[next] = pia_copy(type);
    value->associated_type_count = next + 1;
}

static void pia_dictionary_add_nested(PValue dictionary, PValue nested) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || nested.tag != P_DICTIONARY || nested.dictionary_value == NULL)
        return;
    PiaDict *value = dictionary.dictionary_value;
    size_t next = value->nested_count;
    PiaDict **previous = value->nested;
    value->nested = (PiaDict **)pia_xmalloc(pia_checked_size_mul(sizeof(PiaDict *), next + 1));
    if (next != 0) memcpy(value->nested, previous, pia_checked_size_mul(sizeof(PiaDict *), next));
    value->nested[next] = nested.dictionary_value;
    value->nested_count = next + 1;
}

static int pia_dictionary_has_target(PValue dictionary, const char *target) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || target == NULL) return 0;
    for (size_t index = 0; index < dictionary.dictionary_value->concrete_dispatch_count; index++) {
        const char *candidate = dictionary.dictionary_value->concrete_dispatch_targets[index];
        if (candidate != NULL && strcmp(candidate, target) == 0) return 1;
    }
    return 0;
}

static int pia_dictionary_key_is(PValue dictionary, const char *key) {
    return dictionary.tag == P_DICTIONARY && dictionary.dictionary_value != NULL && dictionary.dictionary_value->key != NULL
        && key != NULL && strcmp(dictionary.dictionary_value->key, key) == 0;
}

static int pia_dictionary_rendered_type_args_is(PValue dictionary, const char *rendered_type_args) {
    return dictionary.tag == P_DICTIONARY && dictionary.dictionary_value != NULL && dictionary.dictionary_value->rendered_type_args != NULL
        && rendered_type_args != NULL && strcmp(dictionary.dictionary_value->rendered_type_args, rendered_type_args) == 0;
}

static const char *pia_dictionary_associated_type(PiaDict *dictionary, const char *name) {
    if (dictionary == NULL || name == NULL) return NULL;
    for (size_t index = 0; index < dictionary->associated_type_count; index++) {
        if (dictionary->associated_type_names[index] != NULL && strcmp(dictionary->associated_type_names[index], name) == 0)
            return dictionary->associated_type_mappings[index];
    }
    return NULL;
}

static PiaDict *pia_dictionary_nested(PiaDict *dictionary, const char *name) {
    if (dictionary == NULL || name == NULL) return NULL;
    for (size_t index = 0; index < dictionary->nested_count; index++) {
        PiaDict *nested = dictionary->nested[index];
        if (nested != NULL && nested->key != NULL && strcmp(nested->key, name) == 0) return nested;
    }
    return NULL;
}

PValue pia_function(PFn fn) { PValue result = pia_make(P_FUNCTION); result.function_value = fn; result.function_env = NULL; return result; }

PValue pia_closure(PFn fn, PValue **captures, size_t count) {
    PValue result = pia_make(P_FUNCTION);
    result.function_value = fn;
    result.function_env = NULL;
    if (count != 0) {
        PValue **saved = (PValue **)pia_xmalloc(pia_checked_size_mul(sizeof(PValue *), count));
        memcpy(saved, captures, pia_checked_size_mul(sizeof(PValue *), count));
        result.function_env = saved;
    }
    return result;
}

PValue pia_indirect_call(PValue fn, PValue *args) {
    if (fn.tag != P_FUNCTION || fn.function_value == NULL) pia_fail("call on non-function value");
    return fn.function_value(args, fn.function_env);
}

PValue pia_unit(void) { return pia_make(P_UNIT); }

static PValue *pia_alloc(void) { PValue *cell = (PValue *)pia_xmalloc(sizeof(PValue)); *cell = pia_make(P_UNIT); return cell; }
PValue pia_bool(int value) { PValue result = pia_make(P_BOOL); result.bool_value = value != 0; return result; }
PValue pia_int(long long value) { PValue result = pia_make(P_INT); result.int_value = value; return result; }
PValue pia_float(double value) { PValue result = pia_make(P_FLOAT); result.float_value = value; return result; }

PValue pia_str_len(const char *data, size_t len) {
    PValue result = pia_make(P_STR);
    result.data = pia_copy_len(data, len);
    result.len = len;
    return result;
}

PValue pia_str(const char *data) { return pia_str_len(data, strlen(data)); }

PValue pia_bytes_len(const char *data, size_t len) {
    PValue result = pia_make(P_BYTES);
    result.data = pia_copy_len(data, len);
    result.len = len;
    return result;
}

PValue pia_list(size_t count, PValue *items) {
    PValue result = pia_make(P_LIST);
    result.item_count = count;
    result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
    if (count != 0) memcpy(result.items, items, sizeof(PValue) * count);
    return result;
}

PValue pia_list_rest(PValue value, size_t start) {
    if (value.tag != P_LIST) pia_fail("list rest requires list");
    if (start > value.item_count) pia_fail("list rest start out of bounds");
    size_t remaining = value.item_count - start;
    return pia_list(remaining, value.items + start);
}

PValue pia_tuple(size_t count, PValue *items) {
    PValue result = pia_list(count, items);
    result.tag = P_TUPLE;
    return result;
}

PValue pia_record_new(const char *name, size_t count, const char **field_names, PValue *items) {
    PValue result = pia_make(P_RECORD);
    result.name = pia_copy(name);
    result.item_count = count;
    result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
    result.field_names = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), count));
    if (count != 0) memcpy(result.items, items, sizeof(PValue) * count);
    for (size_t index = 0; index < count; index++) result.field_names[index] = pia_copy(field_names[index]);
    return result;
}

PValue pia_enum_new(const char *name, size_t count, PValue *items) {
    PValue result = pia_make(P_ENUM);
    result.name = pia_copy(name);
    result.item_count = count;
    result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
    if (count != 0) memcpy(result.items, items, sizeof(PValue) * count);
    return result;
}

PValue pia_exception_new(const char *name, size_t count, PValue *items) {
    PValue result = pia_enum_new(name, count, items);
    result.tag = P_EXCEPTION;
    return result;
}

typedef struct {
    PValue **originals;
    PValue **copies;
    size_t count;
    size_t capacity;
} PiaCloneMemo;

static PValue pia_clone_inner(PValue value, PiaCloneMemo *memo) {
    switch (value.tag) {
        case P_UNIT: return pia_unit();
        case P_BOOL: return pia_bool(value.bool_value);
        case P_INT: return pia_int(value.int_value);
        case P_FLOAT: return pia_float(value.float_value);
        case P_STR: return pia_str_len(value.data == NULL ? "" : value.data, value.len);
        case P_BYTES: return pia_bytes_len(value.data == NULL ? "" : value.data, value.len);
        case P_LIST:
        case P_TUPLE: {
            PValue result = pia_make(value.tag);
            result.item_count = value.item_count;
            if (value.item_count == 0) return result;
            for (size_t index = 0; index < memo->count; index++) {
                if (memo->originals[index] == value.items) {
                    result.items = memo->copies[index];
                    return result;
                }
            }
            result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), value.item_count));
            if (memo->count == memo->capacity) {
                size_t capacity = memo->capacity == 0 ? 8 : memo->capacity * 2;
                memo->originals = (PValue **)pia_xrealloc(memo->originals, pia_checked_size_mul(sizeof(PValue *), capacity));
                memo->copies = (PValue **)pia_xrealloc(memo->copies, pia_checked_size_mul(sizeof(PValue *), capacity));
                memo->capacity = capacity;
            }
            memo->originals[memo->count] = value.items;
            memo->copies[memo->count] = result.items;
            memo->count++;
            for (size_t index = 0; index < value.item_count; index++) result.items[index] = pia_clone_inner(value.items[index], memo);
            return result;
        }
        case P_RECORD: {
            PValue result = pia_make(P_RECORD);
            result.name = pia_copy(value.name == NULL ? "" : value.name);
            result.item_count = value.item_count;
            if (value.item_count == 0) return result;
            for (size_t index = 0; index < memo->count; index++) {
                if (memo->originals[index] == value.items) {
                    result.items = memo->copies[index];
                    return result;
                }
            }
            result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), value.item_count));
            result.field_names = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), value.item_count));
            if (memo->count == memo->capacity) {
                size_t capacity = memo->capacity == 0 ? 8 : memo->capacity * 2;
                memo->originals = (PValue **)pia_xrealloc(memo->originals, pia_checked_size_mul(sizeof(PValue *), capacity));
                memo->copies = (PValue **)pia_xrealloc(memo->copies, pia_checked_size_mul(sizeof(PValue *), capacity));
                memo->capacity = capacity;
            }
            memo->originals[memo->count] = value.items;
            memo->copies[memo->count] = result.items;
            memo->count++;
            for (size_t index = 0; index < value.item_count; index++) {
                result.field_names[index] = pia_copy(value.field_names[index] == NULL ? "" : value.field_names[index]);
                result.items[index] = pia_clone_inner(value.items[index], memo);
            }
            return result;
        }
        case P_ENUM:
        case P_EXCEPTION: {
            PValue result = pia_make(value.tag);
            result.name = pia_copy(value.name == NULL ? "" : value.name);
            result.item_count = value.item_count;
            if (value.item_count == 0) return result;
            for (size_t index = 0; index < memo->count; index++) {
                if (memo->originals[index] == value.items) {
                    result.items = memo->copies[index];
                    return result;
                }
            }
            result.items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), value.item_count));
            if (memo->count == memo->capacity) {
                size_t capacity = memo->capacity == 0 ? 8 : memo->capacity * 2;
                memo->originals = (PValue **)pia_xrealloc(memo->originals, pia_checked_size_mul(sizeof(PValue *), capacity));
                memo->copies = (PValue **)pia_xrealloc(memo->copies, pia_checked_size_mul(sizeof(PValue *), capacity));
                memo->capacity = capacity;
            }
            memo->originals[memo->count] = value.items;
            memo->copies[memo->count] = result.items;
            memo->count++;
            for (size_t index = 0; index < value.item_count; index++) result.items[index] = pia_clone_inner(value.items[index], memo);
            return result;
        }
        case P_FUNCTION: pia_fail("clone requires clonable value"); break;
    }
    return pia_unit();
}

static PValue pia_clone(PValue value) {
    PiaCloneMemo memo;
    memset(&memo, 0, sizeof(memo));
    PValue result = pia_clone_inner(value, &memo);
    if (memo.originals != NULL) free(memo.originals);
    if (memo.copies != NULL) free(memo.copies);
    return result;
}

static int pia_truth(PValue value) {
    if (value.tag != P_BOOL) pia_fail("condition must be bool");
    return value.bool_value;
}

static long long pia_checked_add(long long left, long long right) {
    if ((right > 0 && left > LLONG_MAX - right) || (right < 0 && left < LLONG_MIN - right)) pia_fail("integer overflow");
    return left + right;
}

static long long pia_checked_sub(long long left, long long right) {
    if ((right > 0 && left < LLONG_MIN + right) || (right < 0 && left > LLONG_MAX + right)) pia_fail("integer overflow");
    return left - right;
}

static long long pia_checked_mul(long long left, long long right) {
    unsigned long long a = left < 0 ? (unsigned long long)(-(left + 1)) + 1ULL : (unsigned long long)left;
    unsigned long long b = right < 0 ? (unsigned long long)(-(right + 1)) + 1ULL : (unsigned long long)right;
    int negative = (left < 0) != (right < 0);
    unsigned long long limit = negative ? (unsigned long long)LLONG_MAX + 1ULL : (unsigned long long)LLONG_MAX;
    if (a != 0 && b > limit / a) pia_fail("integer overflow");
    return left * right;
}

static long long pia_checked_div(long long left, long long right) {
    if (right == 0) pia_fail("division by zero");
    if (left == LLONG_MIN && right == -1) pia_fail("integer overflow");
    return left / right;
}

static long long pia_checked_mod(long long left, long long right) {
    if (right == 0) pia_fail("division by zero");
    if (left == LLONG_MIN && right == -1) pia_fail("integer overflow");
    return left % right;
}

static PValue pia_neg(PValue value) {
    if (value.tag == P_INT) {
        if (value.int_value == LLONG_MIN) pia_fail("integer overflow");
        return pia_int(-value.int_value);
    }
    if (value.tag == P_FLOAT) return pia_float(-value.float_value);
    pia_fail("negation requires numeric operand");
    return pia_unit();
}

static int pia_both_numeric(PValue left, PValue right, int integer_only) {
    if (left.tag == P_INT && right.tag == P_INT) return 1;
    if (!integer_only && left.tag == P_FLOAT && right.tag == P_FLOAT) return 1;
    if (!integer_only && left.tag == P_INT && right.tag == P_FLOAT) return 1;
    if (!integer_only && left.tag == P_FLOAT && right.tag == P_INT) return 1;
    return 0;
}

static double pia_number(PValue value) { return value.tag == P_INT ? (double)value.int_value : value.float_value; }
static int pia_result_is_float(PValue left, PValue right) { return left.tag == P_FLOAT || right.tag == P_FLOAT; }

static PValue pia_add(PValue left, PValue right) {
    if (left.tag == P_INT && right.tag == P_INT) return pia_int(pia_checked_add(left.int_value, right.int_value));
    if (left.tag == P_FLOAT || right.tag == P_FLOAT) {
        if (!pia_both_numeric(left, right, 0)) pia_fail("numeric type mismatch");
        return pia_float(pia_number(left) + pia_number(right));
    }
    if (left.tag == P_STR && right.tag == P_STR) {
        size_t len = pia_checked_size_add(left.len, right.len);
        char *data = (char *)pia_xmalloc(pia_checked_size_add(len, 1));
        if (left.len) memcpy(data, left.data, left.len);
        if (right.len) memcpy(data + left.len, right.data, right.len);
        data[len] = '\0';
        PValue result = pia_make(P_STR);
        result.data = data;
        result.len = len;
        return result;
    }
    if (left.tag == P_BYTES && right.tag == P_BYTES) {
        size_t len = pia_checked_size_add(left.len, right.len);
        char *data = (char *)pia_xmalloc(pia_checked_size_add(len, 1));
        if (left.len) memcpy(data, left.data, left.len);
        if (right.len) memcpy(data + left.len, right.data, right.len);
        data[len] = '\0';
        PValue result = pia_make(P_BYTES);
        result.data = data;
        result.len = len;
        return result;
    }
    if (left.tag == P_LIST && right.tag == P_LIST) {
        size_t count = pia_checked_size_add(left.item_count, right.item_count);
        PValue *items = (PValue *)pia_xmalloc(pia_checked_size_mul(sizeof(PValue), count));
        if (left.item_count) memcpy(items, left.items, sizeof(PValue) * left.item_count);
        if (right.item_count) memcpy(items + left.item_count, right.items, sizeof(PValue) * right.item_count);
        PValue result = pia_list(count, items);
        return result;
    }
    pia_fail("invalid operands for +");
    return pia_unit();
}

static PValue pia_arith(PValue left, PValue right, int operation) {
    if (!pia_both_numeric(left, right, operation == 4)) pia_fail("arithmetic type mismatch");
    int use_float = operation != 4 && pia_result_is_float(left, right);
    if (operation == 4) {
        if (left.tag != P_INT || right.tag != P_INT) pia_fail("modulo requires int");
        return pia_int(pia_checked_mod(left.int_value, right.int_value));
    }
    if (left.tag == P_INT && right.tag == P_INT && !use_float) {
        if (operation == 2) return pia_int(pia_checked_sub(left.int_value, right.int_value));
        if (operation == 3) return pia_int(pia_checked_mul(left.int_value, right.int_value));
        if (operation == 5) return pia_int(pia_checked_div(left.int_value, right.int_value));
    }
    double a = pia_number(left);
    double b = pia_number(right);
    if (operation == 2) return pia_float(a - b);
    if (operation == 3) return pia_float(a * b);
    if (operation == 5) {
        if (b == 0.0) pia_fail("division by zero");
        return pia_float(a / b);
    }
    pia_fail("invalid arithmetic operation");
    return pia_unit();
}

static int pia_equal(PValue left, PValue right) {
    if (left.tag != right.tag) {
        if (pia_both_numeric(left, right, 0) && (left.tag == P_INT || left.tag == P_FLOAT) && (right.tag == P_INT || right.tag == P_FLOAT))
            return pia_number(left) == pia_number(right);
        return 0;
    }
    switch (left.tag) {
        case P_UNIT: return 1;
        case P_FUNCTION: return left.function_value == right.function_value && left.function_env == right.function_env;
        case P_BOOL: return left.bool_value == right.bool_value;
        case P_INT: return left.int_value == right.int_value;
        case P_FLOAT: return left.float_value == right.float_value;
        case P_STR:
        case P_BYTES: return left.len == right.len && (left.len == 0 || memcmp(left.data, right.data, left.len) == 0);
        case P_LIST:
        case P_TUPLE:
        case P_ENUM:
        case P_EXCEPTION:
            if (left.item_count != right.item_count) return 0;
            if ((left.tag == P_ENUM || left.tag == P_EXCEPTION) && strcmp(left.name, right.name) != 0) return 0;
            for (size_t index = 0; index < left.item_count; index++) if (!pia_equal(left.items[index], right.items[index])) return 0;
            return 1;
        case P_RECORD:
            if (left.item_count != right.item_count || strcmp(left.name, right.name) != 0) return 0;
            for (size_t index = 0; index < left.item_count; index++) {
                if (strcmp(left.field_names[index], right.field_names[index]) != 0) return 0;
                if (!pia_equal(left.items[index], right.items[index])) return 0;
            }
            return 1;
    }
    return 0;
}

static int pia_compare(PValue left, PValue right) {
    if (left.tag == P_INT && right.tag == P_INT) return left.int_value < right.int_value ? -1 : left.int_value > right.int_value;
    if ((left.tag == P_INT || left.tag == P_FLOAT) && (right.tag == P_INT || right.tag == P_FLOAT)) {
        double a = pia_number(left); double b = pia_number(right);
        return a < b ? -1 : a > b;
    }
    if (left.tag == P_STR && right.tag == P_STR) {
        size_t shorter = left.len < right.len ? left.len : right.len;
        int ordering = shorter == 0 ? 0 : memcmp(left.data, right.data, shorter);
        if (ordering != 0) return ordering < 0 ? -1 : 1;
        return left.len < right.len ? -1 : left.len > right.len;
    }
    if (left.tag == P_BYTES && right.tag == P_BYTES) {
        size_t shorter = left.len < right.len ? left.len : right.len;
        int ordering = shorter == 0 ? 0 : memcmp(left.data, right.data, shorter);
        if (ordering != 0) return ordering < 0 ? -1 : 1;
        return left.len < right.len ? -1 : left.len > right.len;
    }
    pia_fail("ordering requires ordered operands of matching type");
    return 0;
}

static PValue pia_field(PValue value, const char *field_name) {
    if (value.tag != P_RECORD) pia_fail("field access on non-record value");
    for (size_t index = 0; index < value.item_count; index++) if (strcmp(value.field_names[index], field_name) == 0) return value.items[index];
    pia_fail2("unknown field", field_name);
    return pia_unit();
}

static void pia_field_set(PValue value, const char *field_name, PValue replacement) {
    if (value.tag != P_RECORD) pia_fail("field assignment on non-record value");
    for (size_t index = 0; index < value.item_count; index++) {
        if (strcmp(value.field_names[index], field_name) == 0) { value.items[index] = replacement; return; }
    }
    pia_fail2("unknown field", field_name);
}

static void pia_index_set(PValue collection, PValue index_value, PValue replacement) {
    if (index_value.tag != P_INT) pia_fail("index must be int");
    if (index_value.int_value < 0) pia_fail("index out of bounds");
    if (collection.tag != P_LIST) pia_fail("element assignment requires list");
    if ((unsigned long long)index_value.int_value >= (unsigned long long)collection.item_count) pia_fail("index out of bounds");
    size_t index = (size_t)index_value.int_value;
    collection.items[index] = replacement;
}

static PValue pia_index(PValue collection, PValue index_value) {
    if (index_value.tag != P_INT) pia_fail("index must be int");
    if (index_value.int_value < 0) pia_fail("index out of bounds");
    unsigned long long checked_index = (unsigned long long)index_value.int_value;
    if (collection.tag == P_LIST || collection.tag == P_TUPLE) {
        if (checked_index >= (unsigned long long)collection.item_count) pia_fail("index out of bounds");
        size_t index = (size_t)checked_index;
        return collection.items[index];
    }
    if (collection.tag == P_STR) {
        if (checked_index >= (unsigned long long)collection.len) pia_fail("index out of bounds");
        size_t index = (size_t)checked_index;
        return pia_str_len(collection.data + index, 1);
    }
    if (collection.tag == P_BYTES) {
        if (checked_index >= (unsigned long long)collection.len) pia_fail("index out of bounds");
        size_t index = (size_t)checked_index;
        return pia_int((unsigned char)collection.data[index]);
    }
    pia_fail("indexing requires list/str/bytes");
    return pia_unit();
}

static size_t pia_len(PValue value) {
    if (value.tag == P_LIST || value.tag == P_TUPLE || value.tag == P_RECORD || value.tag == P_ENUM || value.tag == P_EXCEPTION) return value.item_count;
    if (value.tag == P_STR || value.tag == P_BYTES) return value.len;
    pia_fail("len requires list/str/bytes/tuple");
    return 0;
}

static void pia_buf_init(PiaBuf *buffer) { buffer->data = NULL; buffer->len = 0; buffer->capacity = 0; }

static void pia_buf_grow(PiaBuf *buffer, size_t extra) {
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

static void pia_buf_add_len(PiaBuf *buffer, const char *data, size_t len) {
    pia_buf_grow(buffer, len);
    if (len) memcpy(buffer->data + buffer->len, data, len);
    buffer->len += len;
    buffer->data[buffer->len] = '\0';
}

static void pia_buf_add(PiaBuf *buffer, const char *data) { pia_buf_add_len(buffer, data, strlen(data)); }
static void pia_buf_char(PiaBuf *buffer, char value) { pia_buf_add_len(buffer, &value, 1); }

static void pia_buf_int(PiaBuf *buffer, long long value) {
    char scratch[64];
    snprintf(scratch, sizeof(scratch), "%lld", value);
    pia_buf_add(buffer, scratch);
}

static void pia_buf_float(PiaBuf *buffer, double value) {
    char scratch[64];
    snprintf(scratch, sizeof(scratch), "%.12g", value);
    pia_buf_add(buffer, scratch);
}

static void pia_render(PiaBuf *buffer, PValue value) {
    switch (value.tag) {
        case P_UNIT: pia_buf_add(buffer, "unit"); return;
        case P_FUNCTION: pia_buf_add(buffer, "<function>"); return;
        case P_BOOL: pia_buf_add(buffer, value.bool_value ? "true" : "false"); return;
        case P_INT: pia_buf_int(buffer, value.int_value); return;
        case P_FLOAT: pia_buf_float(buffer, value.float_value); return;
        case P_STR:
        case P_BYTES: pia_buf_add_len(buffer, value.data, value.len); return;
        case P_LIST:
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

static PValue pia_to_str(PValue value) {
    if (value.tag == P_STR) return value;
    PiaBuf buffer; pia_buf_init(&buffer); pia_render(&buffer, value);
    PValue result = pia_make(P_STR);
    if (buffer.data == NULL) buffer.data = pia_copy("");
    result.data = buffer.data;
    result.len = buffer.len;
    return result;
}

PValue pia_print(PValue value) {
    if (value.tag == P_STR || value.tag == P_BYTES) { if (value.len) fwrite(value.data, 1, value.len, stdout); }
    else { PValue rendered = pia_to_str(value); if (rendered.len) fwrite(rendered.data, 1, rendered.len, stdout); }
    putchar('\n');
    return pia_unit();
}

PValue pia_secure_log(PValue value) { return pia_print(value); }

PValue pia_len_value(PValue value) { return pia_int((long long)pia_len(value)); }
static PValue pia_buf_to_str(PiaBuf *buffer) {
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

PValue pia_panic(PValue message) {
    if (message.tag == P_STR) pia_fail2("panic", message.data);
    pia_fail("panic"); return pia_unit();
}

PValue pia_assert(PValue condition, PValue message) {
    if (!pia_truth(condition)) { if (message.tag == P_STR) pia_fail2("assertion failed", message.data); pia_fail("assertion failed"); }
    return pia_unit();
}

PValue pia_declassify(PValue value, PValue reason, PValue authority) { (void)reason; (void)authority; return value; }

static PiaExnFrame *pia_exn_top = NULL;

PValue pia_raise(PValue value) {
    if (pia_exn_top != NULL) {
        pia_exn_top->value = value;
        longjmp(pia_exn_top->env, 1);
    }
    PValue rendered = pia_to_str(value);
    if (rendered.tag == P_STR) pia_fail2("raised", rendered.data);
    pia_fail("raised"); return pia_unit();
}
|c}
