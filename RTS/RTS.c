#include <stdio.h>
#include <stdlib.h>
#include "RTS.h"

unsigned char *m_heap;
unsigned char *m_new_heap;
size_t m_heap_used = 0;
Word *m_stack;
size_t m_sp = 0;
size_t m_p = 0;
Closure *m_node;
unsigned m_tag;
Word m_rval;

void m_die(const char *msg) {
  fprintf(stderr, "STG runtime error: %s\n", msg);
  exit(1);
}

void *m_alloc(size_t n) {
  size_t a = (n + sizeof(Word) - 1) & ~(sizeof(Word) - 1);
  if (m_heap_used + a > (size_t)STG_HEAP_BYTES) m_die("heap limit reached");
  void *p = m_heap + m_heap_used;
  m_heap_used += a;
  return p;
}

Closure *m_new_node(InfoTable *info, size_t applied, size_t n) {
  size_t slots = applied + n;
  if (slots < 1) slots = 1;  // room for updating!
  size_t s = slots * sizeof(Word);
  Closure *c = (Closure *)
    m_alloc(sizeof(Closure) + s);
  c->info = info;
  c->applied = applied;
  memset(c->slots, 0, s);
  return c;
}

void m_push_upd(Closure *c) {
  if (m_sp + 2 > (size_t)STG_STACK_FRAMES) m_die("stack overflow");
  m_stack[m_sp++] = (Word)m_p;
  m_stack[m_sp++] = (Word)c;
  m_p = m_sp;
}
