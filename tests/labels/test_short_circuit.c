// Tests for short-circuit evaluation guard annotation inference.

// Macro that expands to a bitfield flag check — mimics a production flag-check
// macro. When the condition of an `if` is built from such a macro, Frama-C's
// AST sets e.eloc to the macro-definition line rather than the call site, so
// parse_guard_annotation would search the wrong line without the eloc fix.
// The macro also expands the atom count relative to the annotation, exercising
// the List.nth bounds-check fix.
#define HAS_FLAG(obj, flag) ((obj)->flags & (flag))


struct Node {
    int value;
    struct Node *next;
};

struct Obj {
    unsigned int flags;
    struct Node *data;
};

// Multi-level nested pointer structures
struct Base {
    int enabled;
    int flags;
};

struct Sub {
    struct Base *child;
    int config;
};

struct Set {
    int x;
    int y;
    unsigned int kind;
    struct Sub *sub;
};

struct Top {
    struct Set *child;
    int id;
};

struct Entry {
    int num;
    int tag;
};

// Test 1: Basic pointer chain
// In "ptr && ptr->next", if ptr is NULL:
// - ptr evaluates to false
// - ptr->next is NEVER evaluated (short-circuit)
// - So label "!ptr && ptr->next" is uncoverable
int test_basic(struct Node *ptr) {
    // Lannotate guard: 1->2
    if (ptr && ptr->next) {
        return 1;
    }
    return 0;
}

// Test 2: Three-level chain
// In "A && B && C" with short-circuit:
// - If A is false, B and C never evaluate
// - If A is true but B is false, C never evaluates
// - Only if A and B are both true does C evaluate
int test_three_atoms(struct Node *ptr) {
    // Lannotate guard: 1->2->3
    if (ptr && ptr->next && ptr->next->value > 0) {
        return ptr->next->value;
    }
    return 0;
}

// Test 3: Array bounds check
// In "i >= 0 && i < n && arr[i] > 0":
// - If i < 0, the other conditions never evaluate
// - If i >= 0 but i >= n, arr[i] never evaluates
int test_array(int *arr, int n, int i) {
    // Lannotate guard: 1->2->3
    if (i >= 0 && i < n && arr[i] > 0) {
        return arr[i];
    }
    return 0;
}

// Test 4: Negated guard before dereference
// !p && p->flags should strip to !p
int test_negated_guard(struct Obj *p) {
    // Lannotate guard: 1->2
    if (p && p->flags) {
        return 1;
    }
    return 0;
}

// Test 5: Array dereference pattern
// *(buf + i) && buf should become buf && *(buf + i)
int test_array_deref(int *buf, int i) {
    // Lannotate guard: 1->2
    if (buf && buf[i]) {
        return buf[i];
    }
    return 0;
}

// Test 6: Dereference inside comparison
// (ptr->value & mask) == 2 && ptr should become ptr && (ptr->value & mask) == 2
int test_comparison_deref(struct Node *ptr, unsigned int mask) {
    // Lannotate guard: 1->2
    if (ptr && (ptr->value & mask) == 2) {
        return 1;
    }
    return 0;
}

// Test 7: Bitwise operations with guard
int test_bitwise(struct Obj *p, unsigned int mask) {
    // Lannotate guard: 1->2
    if (p && (p->flags & mask) >> 4 == 2) {
        return 1;
    }
    return 0;
}

// Test 8: Multi-level nested pointers 
// Pattern: ((A || B) || (((C && D) && E) && F))
// A = t->child->x
// B = t->child->y
// C = t->child->kind == 1
// D = t->child->sub (guard for E)
// E = t->child->sub->child (guard for F)
// F = t->child->sub->child->enabled
int test_nested_pointers(struct Top *t) {
    // Lannotate guard: 4->5->6
    if (t->child->x ||
        t->child->y ||
        t->child->kind == 1 &&
        t->child->sub &&
        t->child->sub->child &&
        t->child->sub->child->enabled) {
        return 1;
    }
    return 0;
}

// Test 9: Two independent guard chains with a free atom in the middle
// Atoms: 1=a, 2=a->value>0, 3=x>0 (free), 4=b, 5=b->value>0
// Chain 1: 1->2  (a guards a->value>0)
// Chain 2: 4->5  (b guards b->value>0)
// Atom 3 is independent — not in any chain
int test_two_chains(struct Node *a, int x, struct Node *b) {
    // Lannotate guard: 1->2; 4->5
    if (a && a->value > 0 && x > 0 && b && b->value > 0) {
        return 1;
    }
    return 0;
}

// Test 10: OR-chain where a precomputed boolean guards a pointer dereference
// Models: if (skip || p->value >= q->value)
// skip encodes "q is NULL or otherwise safe to bypass",
// so when it's true the OR short-circuits before q->value is reached.
// Atom 1 = skip (safe scalar)
// Atom 2 = p->value >= q->value  (unsafe if q NULL)
// Guard: !1->2  (OR-chain: atom 2 reachable only when atom 1 is FALSE)
int test_bool_guard(int skip, struct Node *q,
                    struct Node *p) {
    // Lannotate guard: !1->2
    if (skip || p->value >= q->value) {
        return 1;
    }
    return 0;
}

// Test 11: Two independent OR-guarded null-check chains
// Models: if (!ptr1 || !ptr1[0] || !ptr2 || !ptr2[0])
// Atom 1 = ptr1    (safe)
// Atom 2 = ptr1[0] (unsafe if ptr1 NULL — guarded by short-circuit from !ptr1)
// Atom 3 = ptr2    (safe)
// Atom 4 = ptr2[0] (unsafe if ptr2 NULL — guarded by short-circuit from !ptr2)
// Guard chains: 1->2 and 3->4 (independent)
int test_or_null_guards(int *ptr1, int *ptr2) {
    // Lannotate guard: 1->2; 3->4
    if (!ptr1 || !ptr1[0] || !ptr2 || !ptr2[0]) {
        return 1;
    }
    return 0;
}

// Test 12: Multiple guard targets — one atom guards two others, plus OR-chain guard
// Models a two-field equality check with an early-exit flag:
//   e && (del || e->num != num || e->tag != tag)
// Atom 1 = e              (pointer — safe, guards 3 and 4 via &&)
// Atom 2 = del            (safe scalar boolean)
// Atom 3 = e->num != num  (unsafe if e NULL — guarded by 1)
// Atom 4 = e->tag != tag  (unsafe if e NULL — guarded by 1)
// Chain 1->3: e must be non-null for atom 3 to be safe (via &&)
// Chain 1->4: e must be non-null for atom 4 to be safe (via &&)
// Chain 2->3: del guards atom 3 via OR short-circuit
int test_multi_guard(struct Entry *e, int del,
                     int num, int tag) {
    // Lannotate guard: 1->3 ; 1->4 ; 2->3
    if (e && (del ||
              e->num != num ||
              e->tag != tag)) {
        return 1;
    }
    return 0;
}

// Test 13: Macro-expanded condition with AND-chain guard annotation
// Models a pattern where the condition uses a macro that expands to a
// bitfield test such as (obj->flags & flag).
// Without the `eloc` fix, parse_guard_annotation searched the macro-definition
// line instead of the `if` line and missed the annotation.
// Without the bounds-check fix, gen_labels_racc_for_annotated crashed with
// "Failure: nth" when the expansion produced more atoms than expected.
//
// Before expansion: 2 atoms   (p, HAS_FLAG(...) as a whole)
// After Frama-C/Lannotate expansion: 2 atoms (p != 0, p->flags & flag)
// Annotation 1->2: atom 0 guards atom 1.
int test_macro_guard(struct Obj *p, unsigned int flag) {
    // Lannotate guard: 1->2
    if (p && HAS_FLAG(p, flag)) {
        return 1;
    }
    return 0;
}
