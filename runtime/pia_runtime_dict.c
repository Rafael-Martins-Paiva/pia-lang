#define _POSIX_C_SOURCE 200809L
#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <pthread.h>

static PiaDict *pia_dictionary_new(void) {
    PiaDict *dictionary = (PiaDict *)pia_xmalloc(sizeof(PiaDict));
    memset(dictionary, 0, sizeof(*dictionary));
    dictionary->key = pia_copy("");
    dictionary->rendered_type_args = pia_copy("");
    return dictionary;
}

/* Dictionary cache: the base dictionary for a dispatch name is
   built once and kept as an immutable template; each call gets a
   shallow copy (own PiaDict struct, shared immutable strings and
   arrays — augmentation always allocates replacement arrays, so
   copies never disturb the template or each other). */
#define PIA_DICT_CACHE_MAX 512

static char *pia_dict_cache_names[PIA_DICT_CACHE_MAX];
static PValue pia_dict_cache_values[PIA_DICT_CACHE_MAX];
static int pia_dict_cache_count = 0;
static pthread_mutex_t pia_dict_cache_lock = PTHREAD_MUTEX_INITIALIZER;
static int pia_dict_cache_rooted = 0;

static PValue pia_dictionary_shallow_copy(PValue templ) {
    PValue value = pia_make(P_DICTIONARY);
    PiaDict *copy_p = (PiaDict *)pia_xmalloc(sizeof(PiaDict));
    *copy_p = *templ.dictionary_value;
    value.dictionary_value = copy_p;
    return value;
}

PValue pia_dictionary_from_dispatch_name(const char *dispatch_name) {
    PValue value;
    pthread_mutex_lock(&pia_dict_cache_lock);
    if (!pia_dict_cache_rooted) {
        pia_gc_register_root(pia_dict_cache_names,
                             sizeof(pia_dict_cache_names));
        pia_gc_register_root(pia_dict_cache_values,
                             sizeof(pia_dict_cache_values));
        pia_dict_cache_rooted = 1;
    }
    for (int index = 0; index < pia_dict_cache_count; index++) {
        if (strcmp(pia_dict_cache_names[index], dispatch_name) == 0) {
            PValue copy_p = pia_dictionary_shallow_copy(
                pia_dict_cache_values[index]);
            pthread_mutex_unlock(&pia_dict_cache_lock);
            return copy_p;
        }
    }
    value = pia_make(P_DICTIONARY);
    {
        PiaDict *dictionary = pia_dictionary_new();
        dictionary->key = pia_copy(dispatch_name);
        dictionary->concrete_dispatch_targets =
            (char **)pia_xmalloc(sizeof(char *));
        dictionary->concrete_dispatch_targets[0] =
            pia_copy(dispatch_name);
        pia_gc_write_barrier(dictionary->concrete_dispatch_targets,
                             sizeof(char *));
        dictionary->concrete_dispatch_count = 1;
        value.dictionary_value = dictionary;
    }
    if (pia_dict_cache_count < PIA_DICT_CACHE_MAX) {
        pia_dict_cache_names[pia_dict_cache_count] =
            pia_copy(dispatch_name);
        pia_dict_cache_values[pia_dict_cache_count] = value;
        pia_dict_cache_count++;
        value = pia_dictionary_shallow_copy(value);
    }
    pthread_mutex_unlock(&pia_dict_cache_lock);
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

