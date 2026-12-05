#ifndef EFFEKT_BYTEARRAY_C
#define EFFEKT_BYTEARRAY_C

#include <string.h> // For memcopy
#include <stdint.h>
#include <inttypes.h>

// `usable_size` is the usable size of a heap block (at least what was requested),
// used in string concat in order to append into its spare room
#if defined(__APPLE__)
#include <malloc/malloc.h>
#define usable_size(p) malloc_size(p)
#elif defined(_WIN32)
#include <malloc.h>
#define usable_size(p) _msize(p)
#else
#include <malloc.h>
#define usable_size(p) malloc_usable_size(p)
#endif

/** We represent bytearrays like positive types.
 *
 *  - The field `tag` contains the size
 *  - The field `obj` points to memory with the following layout:
 *
 *       +--[ Header ]--+--------------+
 *       | Rc  | Eraser | Contents ... |
 *       +--------------+--------------+
 *
 * The eraser only frees the object.
 */


void c_bytearray_erase(struct Pos value) { free(value.obj); }

// The eraser of string literals, which are global objects that are never freed.
// Therefore, unlike `c_bytearray_erase`, they must not free their object.
void c_bytearray_erase_noop(struct Pos value) { (void)value; }

struct Pos c_bytearray_new(const Int size) {
  void *objPtr = malloc(sizeof(struct Header) + size);
  struct Header *headerPtr = objPtr;
  *headerPtr = (struct Header) { .rc = 0, .eraser = c_bytearray_erase, };
  return (struct Pos) {
    .tag = size,
    .obj = objPtr,
  };
}

Int c_bytearray_size(const struct Pos arr) {
  erasePositive(arr);
  return arr.tag;
}

Byte c_bytearray_get(const struct Pos arr, const Int index) {
  Byte *dataPtr = arr.obj + sizeof(struct Header);
  Byte element = dataPtr[index];
  erasePositive(arr);
  return element;
}

struct Pos c_bytearray_set(const struct Pos arr, const Int index, const Byte value) {
  Byte *dataPtr = arr.obj + sizeof(struct Header);
  dataPtr[index] = value;
  erasePositive(arr);
  return Unit;
}

// Internal Operations

uint8_t* c_bytearray_data(const struct Pos arr) {
    uint8_t *data = arr.obj + sizeof(struct Header);
    return data;
}

struct Pos c_bytearray_copy(const struct Pos source, const Int sourceOffset,
                            const struct Pos target, const Int targetOffset,
                            const Int length) {
  // memmove, not memcpy: the ranges may overlap, and may even be the same bytearray
  memmove(c_bytearray_data(target) + targetOffset,
          c_bytearray_data(source) + sourceOffset, length);
  erasePositive(source);
  erasePositive(target);
  return Unit;
}

struct Pos c_bytearray_construct(const uint64_t n, const uint8_t *data) {
    struct Pos arr = c_bytearray_new(n);
    memcpy(c_bytearray_data(arr), data, n);
    return arr;
}

// The slow path of `uniqueByteArray` (in rts.ll): make a copy of `arr`, because we're sharing ours with someone else.
// Strings are immutable and but bytearrays are not, so when converting, we must not share.
struct Pos c_bytearray_copy_shared(const struct Pos arr) {
    struct Pos copy = c_bytearray_construct(arr.tag, c_bytearray_data(arr));
    erasePositive(arr);
    return copy;
}

// Complex Operations

struct Pos c_bytearray_from_nullterminated_string(const char *data) {
    uint64_t n = 0;
    while (data[n]) n++;

    return c_bytearray_construct(n, (uint8_t*)data);
}

// Borrows `arr` (i.e., the caller erases it).
// Freeing the result is the job of the caller.
char* c_bytearray_into_nullterminated_string(const struct Pos arr) {
    uint64_t size = arr.tag;

    char* result = malloc(size + 1);

    memcpy(result, c_bytearray_data(arr), size);

    result[size] = '\0';

    return result;
}

// TODO do this in Effekt
struct Pos c_bytearray_show_Int(const Int n) {
    char str[24];
    snprintf(str, sizeof(str), "%" PRId64, n);
    return c_bytearray_from_nullterminated_string(str);
}

// TODO do this in Effekt
struct Pos c_bytearray_show_Char(const uint64_t n) {
    char str[5] = {0};  // Max 4 bytes for UTF-8 + 1 for null terminator
    unsigned char *buf = (unsigned char *)str;

    if (n < 0x80) {  // 1-byte sequence
        buf[0] = (unsigned char)n;
    } else if (n < 0x800) {  // 2-byte sequence
        buf[0] = (unsigned char)(0xC0 | (n >> 6));
        buf[1] = (unsigned char)(0x80 | (n & 0x3F));
    } else if (n < 0x10000) {  // 3-byte sequence
        buf[0] = (unsigned char)(0xE0 | (n >> 12));
        buf[1] = (unsigned char)(0x80 | ((n >> 6) & 0x3F));
        buf[2] = (unsigned char)(0x80 | (n & 0x3F));
    } else if (n < 0x110000) {  // 4-byte sequence
        buf[0] = (unsigned char)(0xF0 | (n >> 18));
        buf[1] = (unsigned char)(0x80 | ((n >> 12) & 0x3F));
        buf[2] = (unsigned char)(0x80 | ((n >> 6) & 0x3F));
        buf[3] = (unsigned char)(0x80 | (n & 0x3F));
    }

    return c_bytearray_from_nullterminated_string(str);
}

// TODO do this in Effekt
struct Pos c_bytearray_show_Byte(const Byte n) {
    char str[5]; // |"0x" ++ <2 hex digits> ++ '\0'| = 5
    snprintf(str, sizeof str, "0x%02" PRIX8, (uint8_t)n);
    return c_bytearray_from_nullterminated_string(str);
}

// TODO do this in Effekt
struct Pos c_bytearray_show_Double(const Double x) {
    char str[64]; // TODO is this large enough?
    snprintf(str, sizeof(str), "%g", x);
    return c_bytearray_from_nullterminated_string(str);
}

// TODO do this in Effekt
struct Pos c_bytearray_concatenate(const struct Pos left, const struct Pos right) {
    uint64_t left_size = left.tag;
    uint64_t right_size = right.tag;
    // if we're the only ones holding a reference to the `left` and `|left| >= |right|`, append `right` in place
    if (left.obj != NULL && ((struct Header*) left.obj)->rc == 0 && left_size >= right_size) {
        size_t needed = sizeof(struct Header) + left_size + right_size;
        void *objPtr = left.obj;
        // double the size if we need to
        if (usable_size(objPtr) < needed) {
            size_t doubled = 2 * (sizeof(struct Header) + left_size);
            objPtr = realloc(objPtr, doubled > needed ? doubled : needed);
        }
        memcpy((uint8_t*) objPtr + sizeof(struct Header) + left_size, c_bytearray_data(right), right_size);
        erasePositive(right);
        return (struct Pos) { .tag = left_size + right_size, .obj = objPtr };
    }
    // early exit for rhs or lhs being empty strings
    if (right_size == 0) {
        erasePositive(right);
        return left;
    }
    if (left_size == 0) {
        erasePositive(left);
        return right;
    }

    const struct Pos concatenated = c_bytearray_new(left_size + right_size);
    // two memcpys rather than a byte loop with a branch per byte
    memcpy(c_bytearray_data(concatenated), c_bytearray_data(left), left_size);
    memcpy(c_bytearray_data(concatenated) + left_size, c_bytearray_data(right), right_size);

    erasePositive(left);
    erasePositive(right);
    return concatenated;
}

// TODO do this in Effekt
struct Pos c_bytearray_equal(const struct Pos left, const struct Pos right) {
    uint64_t left_size = left.tag;
    uint64_t right_size = right.tag;
    if (left_size != right_size) {
        erasePositive(left);
        erasePositive(right);
        return BooleanFalse;
    }

    int cmp = memcmp(c_bytearray_data(left), c_bytearray_data(right), left_size);
    erasePositive(left);
    erasePositive(right);
    return (cmp == 0 ? BooleanTrue : BooleanFalse);
}

Int c_bytearray_compare(const struct Pos left, const struct Pos right) {
    uint64_t left_size = left.tag;
    uint64_t right_size = right.tag;
    uint64_t min_size = (left_size < right_size) ? left_size : right_size;
    
    uint8_t* left_data = c_bytearray_data(left);
    uint8_t* right_data = c_bytearray_data(right);

    if (left_data == right_data) {
        erasePositive(left);
        erasePositive(right);   
        return 0;
    }

    int cmp = memcmp(left_data, right_data, min_size);

    erasePositive(left);
    erasePositive(right);

    if (cmp < 0) {
        return -1;
    } else if (cmp > 0) {
        return 1;
    }
    
    if (left_size < right_size) {
        return -1;
    } else if (left_size > right_size) {
        return 1;
    }

    return 0;
}

// TODO deprecate
struct Pos c_bytearray_substring(const struct Pos str, uint64_t start, uint64_t end) {
    const struct Pos substr = c_bytearray_new(end - start);
    for (uint64_t j = 0; j < substr.tag; ++j) {
        c_bytearray_data(substr)[j] = c_bytearray_data(str)[start+j];
    }
    erasePositive(str);
    return substr;
}

// TODO deprecate
uint32_t c_bytearray_character_at(const struct Pos str, const uint64_t index) {
    const uint8_t *bytes = c_bytearray_data(str);
    uint8_t first_byte = bytes[index];
    uint32_t character = 0;

    uint32_t size = str.tag;

    if (first_byte < 0x80) {
        // Single-byte character (0xxxxxxx)
        character = first_byte;
    } else if ((first_byte & 0xE0) == 0xC0) {
        // Two-byte character (110xxxxx 10xxxxxx)
        if (index + 1 < size) {
            character = ((first_byte & 0x1F) << 6) |
                        (bytes[index + 1] & 0x3F);
        }
    } else if ((first_byte & 0xF0) == 0xE0) {
        // Three-byte character (1110xxxx 10xxxxxx 10xxxxxx)
        if (index + 2 < size) {
            character = ((first_byte & 0x0F) << 12) |
                        ((bytes[index + 1] & 0x3F) << 6) |
                        (bytes[index + 2] & 0x3F);
        }
    } else if ((first_byte & 0xF8) == 0xF0) {
        // Four-byte character (11110xxx 10xxxxxx 10xxxxxx 10xxxxxx)
        if (index + 3 < size) {
            character = ((first_byte & 0x07) << 18) |
                        ((bytes[index + 1] & 0x3F) << 12) |
                        ((bytes[index + 2] & 0x3F) << 6) |
                        (bytes[index + 3] & 0x3F);
        }
    }

    erasePositive(str);
    return character;
}

#endif
