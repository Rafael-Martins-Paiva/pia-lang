#define _POSIX_C_SOURCE 200809L
#include "pia_runtime.h"
#include "pia_runtime_internal.h"
#include <string.h>
#include <pthread.h>

static PiaDict *pia_dictionary_new(void) {
    PiaDict *dictionary = (PiaDict *)pia_xmalloc(sizeof(PiaDict));
    memset(dictionary, 0, sizeof(*dictionary));
    dictionary->key = pia_copy("");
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
        pia_gc_write_barrier(&pia_dict_cache_names[pia_dict_cache_count],
                             sizeof(char *));
        pia_dict_cache_values[pia_dict_cache_count] = value;
        pia_gc_write_barrier(&pia_dict_cache_values[pia_dict_cache_count],
                             sizeof(PValue));
        pia_dict_cache_count++;
        value = pia_dictionary_shallow_copy(value);
    }
    pthread_mutex_unlock(&pia_dict_cache_lock);
    return value;
}

static int pia_dictionary_valid(PValue dictionary) {
    return dictionary.tag == P_DICTIONARY && dictionary.dictionary_value != NULL;
}

void pia_dictionary_set_key(PValue dictionary, const char *key) {
    if (!pia_dictionary_valid(dictionary) || key == NULL) return;
    dictionary.dictionary_value->key = pia_copy(key);
    pia_gc_write_barrier(&dictionary.dictionary_value->key, sizeof(char *));
}

void pia_dictionary_add_target(PValue dictionary, const char *target) {
    if (!pia_dictionary_valid(dictionary) || target == NULL || pia_dictionary_has_target(dictionary, target))
        return;
    PiaDict *value = dictionary.dictionary_value;
    size_t next = value->concrete_dispatch_count;
    char **previous = value->concrete_dispatch_targets;
    size_t grown_bytes = pia_checked_size_mul(sizeof(char *),
                                              pia_checked_size_add(next, 1));
    value->concrete_dispatch_targets = (char **)pia_xmalloc(grown_bytes);
    if (next != 0) memcpy(value->concrete_dispatch_targets, previous,
                          pia_checked_size_mul(sizeof(char *), next));
    value->concrete_dispatch_targets[next] = pia_copy(target);
    pia_gc_write_barrier(value->concrete_dispatch_targets, grown_bytes);
    value->concrete_dispatch_count = next + 1;
}

int pia_dictionary_has_target(PValue dictionary, const char *target) {
    if (!pia_dictionary_valid(dictionary) || target == NULL) return 0;
    for (size_t index = 0; index < dictionary.dictionary_value->concrete_dispatch_count; index++) {
        const char *candidate = dictionary.dictionary_value->concrete_dispatch_targets[index];
        if (candidate != NULL && strcmp(candidate, target) == 0) return 1;
    }
    return 0;
}

int pia_dictionary_key_is(PValue dictionary, const char *key) {
    return pia_dictionary_valid(dictionary) && dictionary.dictionary_value->key != NULL
        && key != NULL && strcmp(dictionary.dictionary_value->key, key) == 0;
}
