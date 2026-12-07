/* Calls with ghost arguments in the places a call can appear: the frame pushed for
   the call is popped by the callee, and the call's value is passed on unchanged. */
struct s {
  int x;
  int a[4];
};

int foo(int p)
/*@ requires cn_ghost integer n, integer m; p == n + m; ensures return == p; @*/
{
  return p;
}

int *self(int *p)
/*@ requires cn_ghost integer n; n == 3; ensures return == p; @*/
{
  return p;
}

const int *as_const(int *p)
/*@ requires cn_ghost integer n; n == 3; ensures return == p; @*/
{
  return p;
}

struct s make(int p)
/*@ requires cn_ghost integer n; p == n; @*/
{
  struct s r;
  r.x = p;
  return r;
}

void nothing(int p)
/*@ requires cn_ghost integer n; p == n; @*/
{
}

int main(void)
{
  int y;
  struct s s;
  struct s *q = &s;
  int a[8];
  int k = 2;
  int z = 5;
  int (*fp)(int) = foo;
  y = foo(6 /*@ 2, 4 @*/);
  q->x = foo(6 /*@ 2, 4 @*/);
  s.a[1] = foo(6 /*@ 2, 4 @*/);
  y += foo(6 /*@ 2, 4 @*/);
  a[foo(1 /*@ 0, 1 @*/)] = 7;
  y = a[foo(1 /*@ 0, 1 @*/)];
  y = foo(k /*@ 1, 1 @*/);
  y = foo(foo(k /*@ 1, 1 @*/) /*@ 0, 2 @*/);
  y = *self(&z /*@ 3 @*/);
  *self(&z /*@ 3 @*/) = 9;
  const int *c = as_const(&z /*@ 3 @*/);
  struct s t = make(4 /*@ 4 @*/);
  nothing(7 /*@ 7 @*/);
  y = fp(6 /*@ 2, 4 @*/) + (*fp)(k /*@ 2, 0 @*/);
  return y - 8 + q->x - 6 + s.a[1] - 6 + a[1] - 7 + z - 9 + *c - 9 + t.x - 4;
}
