#ifndef STG_RTS
#define STG_RTS

#include <stdint.h>
#include <string.h>

typedef uintptr_t Word;

#define STG_HEAP_BYTES (768u * 1024u * 1024u)
#define STG_STACK_FRAMES (8u * 1024u * 1024u)

typedef struct InfoTable InfoTable;
typedef struct Closure Closure;

struct InfoTable {
  void *enter;  // Code label for closure entry
};

struct Closure {
  InfoTable *info;
  size_t applied;
  Word slots[];
};

extern unsigned char *m_heap;
extern size_t m_heap_used;
extern Word *m_stack;  // base of the stack
extern size_t m_sp;  // points to the top of the stack (the next slot)
extern size_t m_p;   // points next to the update frame (0 when none)
extern Closure *m_node;  // Register
extern unsigned m_tag;  // Register for case split
extern Word m_rval;  // Register for return literal

void m_die(const char *msg);
void *m_alloc(size_t n);
Closure *m_new_node(InfoTable *info, size_t applied, size_t n);
void m_push_upd(Closure *c);

#endif
