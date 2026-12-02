/* A call with ghost arguments as the whole initialiser of a declaration: the wrapper
   around the call sits inside the registration of the declared variable. */
int foo(int p)
/*@ requires cn_ghost integer n, integer m; p == n + m; ensures return == p; @*/
{
  return p;
}

int main(void)
{
  int a[2] = { 1, 2 };
  int *q = &a[1];
  int y = foo(6 /*@ 2, 4 @*/);
  int w = foo(a[0] /*@ 0, 1 @*/), v = foo(*q /*@ 1, 1 @*/);
  int z = a[0] + *q;
  return y - 6 + w - 1 + v - 2 + z - 3;
}
