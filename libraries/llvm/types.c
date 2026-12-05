#ifndef EFFEKT_TYPES_C
#define EFFEKT_TYPES_C

typedef int64_t Int;
typedef double Double;
typedef uint8_t Byte;
typedef void* CObject;

// A C function called from Effekt owns the managed values it receives (`struct Pos`, `struct Neg`, `Stack`):
// it erases each one, passes it on, or keeps it. Helpers called from C (such as `c_bytearray_data`) borrow instead.
struct Pos {
    uint64_t tag; // type-local tag
    void *obj; // pointer into the heap
};

// an eraser receives the value that points to an object, erases the fields of the object and frees it
typedef void (*Eraser)(struct Pos value);

struct Header {
    uint64_t rc;
    Eraser eraser;
};

struct Neg {
    void *vtable;
    void *obj;
};

static const struct Pos Unit = (struct Pos) { .tag = 0, .obj = NULL, };
static const struct Pos BooleanFalse = (struct Pos) { .tag = 0, .obj = NULL, };
static const struct Pos BooleanTrue = (struct Pos) { .tag = 1, .obj = NULL, };

typedef struct Pos String;

struct StackValue;

typedef struct StackValue* Stack;


// Defined in rts.ll

extern void resume_Int(Stack, Int);
extern void resume_Pos(Stack, struct Pos);

extern void run(struct Neg);
extern void run_Int(struct Neg, Int);
extern void run_Pos(struct Neg, struct Pos);

// Reference counting primitives defined in LLVM
extern void eraseNegative(struct Neg);
extern void erasePositive(struct Pos);
extern void eraseStack(Stack);

extern void shareNegative(struct Neg);
extern void sharePositive(struct Pos);
extern void shareStack(Stack);

// Objects managed by Effekt that C can hold (`C::Obj`), freed by their eraser.
// A C function receiving one owns that reference: it calls `effekt_erase` when done or keeps it.
extern CObject effekt_alloc(Eraser eraser, uint64_t size);
extern void effekt_share(CObject object);
extern void effekt_erase(CObject object);

#endif
