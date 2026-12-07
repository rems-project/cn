/* Struct members that cannot be assigned: a const array, a const struct, and an array
   of structs with a const member. The code generated for such a struct must compile. */
struct name {
  const char chars[4];
  int len;
};

struct pair {
  const int x;
  int y;
};

struct pairs {
  struct pair ps[2];
  const struct pair p;
  int n;
};

int second_char(struct name *p)
/*@ requires take N = RW<struct name>(p);
    ensures take N2 = RW<struct name>(p); N2 == N; return == N.chars[1] + N.len; @*/
{
  return p->chars[1] + p->len;
}

int second_y(struct pairs *p)
/*@ requires take P = RW<struct pairs>(p);
    ensures take P2 = RW<struct pairs>(p); P2 == P; return == P.ps[1].y + P.n; @*/
{
  return p->ps[1].y + p->n;
}

int main(void)
{
  struct name nm = { { 1, 2, 3, 4 }, 4 };
  struct pairs prs;
  prs.ps[0].y = 8;
  prs.ps[1].y = 10;
  prs.n = 1;
  return (second_char(&nm) == 6 && second_y(&prs) == 11) ? 0 : 1;
}
