
#include <stdlib.h>
#include <stddef.h>
#include <stdbool.h>
#include <stdio.h>

typedef size_t Port;
typedef Port *Wire;
typedef struct Node { Port p0; Port p1; } *Node;

typedef enum {
  W =  0b00,
  E = 0b010,
  N = 0b110,
  X = 0b001,
  Y = 0b101,
  L = 0b011,
  G = 0b111,
} Tag;

//// Allocator ////

Node free_list = NULL;
Node buffer = NULL;
ptrdiff_t buffer_len = 0;
size_t base_addr = SIZE_MAX;

void free_node(Node node) {
  node->p0 = (Port)free_list;
  free_list = node;
}

Node alloc_node() {
  if (free_list == NULL) {
    if (buffer_len == 0) {
      buffer_len = (buffer_len + 65536) * 2;
      buffer = malloc(buffer_len * sizeof(struct Node));
      if ((size_t)buffer < base_addr) base_addr = (size_t)buffer;
    }
    Node node = buffer;
    buffer += 1;
    buffer_len -= 1;
    return node;
  } else {
    Node node = free_list;
    free_list = (Node)node->p0;
    return node;
  }
}

//// Linking ////

Node actives = NULL;

void wire(Wire a, Wire b) {
  *a = (Port)b;
  *b = (Port)a;
}

void link(Port a, Port b) {
  bool aw = (a & 0b11) == W;
  bool bw = (b & 0b11) == W;
  if (aw) *(Wire)a = b;
  if (bw) *(Wire)b = a;
  if (!aw & !bw) {
    Node pair = alloc_node();
    pair->p0 = a;
    pair->p1 = b;
    Node cons = alloc_node();
    cons->p0 = (Port)pair;
    cons->p1 = (Port)actives;
    actives = cons;
  }
}

//// Interactions ////

void annihilate(Port a, Port b) {
  Node an = (Node)(a & ~0b111);
  Node bn = (Node)(b & ~0b111);
  link(an->p0, bn->p0);
  link(an->p1, bn->p1);
  free_node(an);
  free_node(bn);
}

void commute(Port a, Port b) {
  Tag A = a & 0b111;
  Tag B = b & 0b111;

  Node an = (Node)(a & ~0b111);
  Node bn = (Node)(b & ~0b111);
  Node a0 = alloc_node();
  Node b0 = alloc_node();
  Node a1 = alloc_node();
  Node b1 = alloc_node();

  wire(&a0->p0, &b0->p0);
  wire(&a0->p1, &b1->p0);
  wire(&a1->p0, &b0->p1);
  wire(&a1->p1, &b1->p1);

  link(an->p0, B|(Port)b0);
  link(an->p1, B|(Port)b1);
  link(bn->p0, A|(Port)a0);
  link(bn->p1, A|(Port)a1);

  free_node(an);
  free_node(bn);
}

void copy(Port a, Port b) {
  Node bn = (Node)(b & ~0b111);
  link(bn->p0, a);
  link(bn->p1, a);
  free_node(bn);
}

void operation(Port l, Port o) {
  Tag O = o & 0b111;
  Node on = (Node)(o & ~0b111);
  Port r = on->p0;
  if ((r & 0b111) == N) {
    Node n0 = alloc_node();
    Node n1 = alloc_node();
    n0->p0 = X|(Port)n1;
    if (O == X ? l == r : O == L ? l < r : l > r) {
      wire(&n1->p0, &n0->p1);
      n1->p1 = E;
    } else {
      n1->p0 = E;
      wire(&n1->p1, &n0->p1);
    }
    link(on->p1, X|(Port)n0);
  } else {
    Tag R = O == X ? X : O ^ (L ^ G);
    Node nn = alloc_node();
    nn->p0 = l;
    link(on->p0, R|(Port)nn);
    link(on->p1, (Port)&nn->p1);
  }
  free_node(on);
}

void interact(Port a, Port b) {
  if ((a & 1) > (b & 1)) { Port c; c = a; a = b; b = c; }
  if (!(a & 1)) {
    if (!(b & 1)) return;
    else if ((a & 0b111) == E || (b & 0b111) == Y) copy(a, b);
    else operation(a, b);
  }
  else if ((a & 0b111) == (b & 0b111)) annihilate(a, b);
  else commute(a, b);
}

void reduce() {
  while (actives != NULL) {
    Node old = actives;
    Node pair = (Node)actives->p0;
    actives = (Node)actives->p1;
    free_node(old);
    interact(pair->p0, pair->p1);
    free_node(pair);
  }
}

//// Language ////

Port push(Wire stack) {
  Node n = alloc_node();
  link(*stack, (Port)&n->p1);
  link((Port)stack, X|(Port)n);
  return (Port)&n->p0;
}

Port pop(Wire stack) {
  Node n = alloc_node();
  link(*stack, X|(Port)n);
  link((Port)stack, (Port)&n->p1);
  return (Port)&n->p0;
}

Port lib_fn(Tag F) {
  Node n0 = alloc_node();
  Node n1 = alloc_node();
  Node n2 = alloc_node();
  Node n3 = alloc_node();
  n0->p0 = E;
  n0->p1 = X|(Port)n1;
  n1->p0 = X|(Port)n2;
  n2->p0 = F|(Port)n3;
  wire(&n3->p0, &n2->p1);
  wire(&n3->p1, &n1->p1);
  return X|(Port)n0;
}

Port library() {
  Port library = E;
  link(push(&library), lib_fn(G)); // print
  link(push(&library), lib_fn(L)); // lt
  link(push(&library), lib_fn(X)); // eq
  link(push(&library), lib_fn(L)); // read
  return library;
}

Port memory;
Wire stack;
Wire hold;

Wire input;
Wire output;

bool command(char command) {
  switch (command) {
    case 'E': { link(pop(stack), E); return true; }
    case 'X': case 'Y': {
      Tag N = command == 'X' ? X : Y;
      Node n = alloc_node();
      link(pop(stack), N|(Port)n);
      link(push(stack), (Port)&n->p1);
      link(push(stack), (Port)&n->p0);
      return true;
    }

    case 'L': { link(pop(stack), pop(stack)); return true; }
    case 'W': { link(push(stack), push(stack)); return true; }

    case 'H': { link(pop(stack), push(hold)); return true; }
    case 'U': { link(pop(hold), push(stack)); return true; }
    case 'S': {
      Port a = pop(stack);
      Port b = pop(hold);
      link(push(stack), b);
      link(push(hold), a);
      return true;
    }

    case -1: return false;
    case 'P': { *output = memory; return false; }
    case 'B': {
      Port machine = pop(stack);
      link(memory, E);

      Node io = alloc_node();
      wire(&io->p0, input);
      wire(&io->p1, output);
      link(pop(&machine), X|(Port)io);

      link(pop(&machine), library());

      link(machine, E);

      return false;
    }

    default: return true;
  }
}

void debug(Port p) {
  if ((p & 0b11) == W) {
    Port q = *(Wire)p;
    printf("%lx", ((p > q ? q : p) - base_addr) / sizeof(Port));
  } else if (!(p & 1)) {
    if ((p & 0b111) == N) {
      printf("#%ld", p >> 3);
    } else {
      printf("_");
    }
  } else {
    char c;
    switch (p & 0b111) {
      case X: c = 'x'; break;
      case Y: c = 'y'; break;
      case L: c = 'l'; break;
      case G: c = 'g'; break;
    }
    Node n = (Node)(p & ~0b111);
    printf("%c(", c);
    debug(n->p0);
    printf(" ");
    debug(n->p1);
    printf(")");
  }
}

int main() {
  if (_Alignof(Port) < 4 || _Alignof(max_align_t) < 8) {
    fprintf(stderr, "insufficient alignment for pointer tags\n");
    return 1;
  }
  
  Node mem = alloc_node();
  memory = X|(Port)mem;
  stack = &mem->p0; *stack = E;
  hold = &mem->p1; *hold = E;

  Node io = alloc_node();
  input = &io->p0;
  output = &io->p1;

  while (command(getchar()));

  while (true) {
    reduce();
    Tag tag = (*input & 0b111);
    Node n = (Node) (*input & ~0b111);
    if (tag == L) { // read
      char c = getchar();
      if (c == -1) break;
      link((Port)input, n->p0);
      link(n->p1, c << 3 | N);
    } else if (tag == G) { // print
      link((Port)input, n->p0);
      if ((n->p1 & 0b111) != N) break;
      putchar(n->p1 >> 3);
    } else {
      break;
    }
    free_node(n);
  }

  if (*output != (Port)input) {
    debug(*output);
    printf("\n");
  }
}
