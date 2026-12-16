#include "pia_runtime.h"
#include "pia_runtime_internal.h"

static PiaDict *pia_dictionary_new(void) {
    PiaDict *dictionary = (PiaDict *)pia_xmalloc(sizeof(PiaDict));
    memset(dictionary, 0, sizeof(*dictionary));
    dictionary->key = pia_copy("");
    dictionary->rendered_type_args = pia_copy("");
    return dictionary;
}

PValue pia_dictionary_from_dispatch_name(const char *dispatch_name) {
    PValue value = pia_make(P_DICTIONARY);
    PiaDict *dictionary = pia_dictionary_new();
    dictionary->key = pia_copy(dispatch_name);
    dictionary->concrete_dispatch_targets = (char **)pia_xmalloc(sizeof(char *));
    dictionary->concrete_dispatch_targets[0] = pia_copy(dispatch_name);
    pia_gc_write_barrier(dictionary->concrete_dispatch_targets, sizeof(char *));
    dictionary->concrete_dispatch_count = 1;
    value.dictionary_value = dictionary;
    return value;
}

int pia_dictionary_has_target(PValue dictionary, const char *target);

void pia_dictionary_set_key(PValue dictionary, const char *key) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || key == NULL) return;
    dictionary.dictionary_value->key = pia_copy(key);
    pia_gc_write_barrier(&dictionary.dictionary_value->key, sizeof(char *));
}

void pia_dictionary_add_target(PValue dictionary, const char *target) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || target == NULL || pia_dictionary_has_target(dictionary, target))
        return;
    PiaDict *value = dictionary.dictionary_value;
    size_t next = value->concrete_dispatch_count;
    char **previous = value->concrete_dispatch_targets;
    value->concrete_dispatch_targets = (char **)pia_xmalloc(pia_checked_size_mul(sizeof(char *), next + 1));
    if (next != 0) memcpy(value->concrete_dispatch_targets, previous, pia_checked_size_mul(sizeof(char *), next));
    value->concrete_dispatch_targets[next] = pia_copy(target);
    pia_gc_write_barrier(value->concrete_dispatch_targets,
                         pia_checked_size_mul(sizeof(char *), next + 1));
    value->concrete_dispatch_count = next + 1;
}

void pia_dictionary_set_rendered_type_args(PValue dictionary, const char *rendered_type_args) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || rendered_type_args == NULL) return;
    dictionary.dictionary_value->rendered_type_args = pia_copy(rendered_type_args);
    pia_gc_write_barrier(&dictionary.dictionary_value->rendered_type_args, sizeof(char *));
}

void pia_dictionary_add_associated_type(PValue dictionary, const char *name, const char *type) {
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
    pia_gc_write_barrier(value->associated_type_names,
                         pia_checked_size_mul(sizeof(char *), next + 1));
    pia_gc_write_barrier(value->associated_type_mappings,
                         pia_checked_size_mul(sizeof(char *), next + 1));
    value->associated_type_count = next + 1;
}

void pia_dictionary_add_nested(PValue dictionary, PValue nested) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || nested.tag != P_DICTIONARY || nested.dictionary_value == NULL)
        return;
    PiaDict *value = dictionary.dictionary_value;
    size_t next = value->nested_count;
    PiaDict **previous = value->nested;
    value->nested = (PiaDict **)pia_xmalloc(pia_checked_size_mul(sizeof(PiaDict *), next + 1));
    if (next != 0) memcpy(value->nested, previous, pia_checked_size_mul(sizeof(PiaDict *), next));
    value->nested[next] = nested.dictionary_value;
    pia_gc_write_barrier(value->nested,
                         pia_checked_size_mul(sizeof(PiaDict *), next + 1));
    value->nested_count = next + 1;
}

int pia_dictionary_has_target(PValue dictionary, const char *target) {
    if (dictionary.tag != P_DICTIONARY || dictionary.dictionary_value == NULL || target == NULL) return 0;
    for (size_t index = 0; index < dictionary.dictionary_value->concrete_dispatch_count; index++) {
        const char *candidate = dictionary.dictionary_value->concrete_dispatch_targets[index];
        if (candidate != NULL && strcmp(candidate, target) == 0) return 1;
    }
    return 0;
}

int pia_dictionary_key_is(PValue dictionary, const char *key) {
    return dictionary.tag == P_DICTIONARY && dictionary.dictionary_value != NULL && dictionary.dictionary_value->key != NULL
        && key != NULL && strcmp(dictionary.dictionary_value->key, key) == 0;
}

int pia_dictionary_rendered_type_args_is(PValue dictionary, const char *rendered_type_args) {
    return dictionary.tag == P_DICTIONARY && dictionary.dictionary_value != NULL && dictionary.dictionary_value->rendered_type_args != NULL
        && rendered_type_args != NULL && strcmp(dictionary.dictionary_value->rendered_type_args, rendered_type_args) == 0;
}

