/* A function without a specification is passed a ghost argument, and calls foo without
   the one foo needs: foo must not take the frame meant for its caller. */
int foo(int p)
/*@ requires cn_ghost integer n; p == n; ensures return == p; @*/
{
  return p;
}

int u(int p)
{
  return foo(p);
}

int main(void)
{
  int y = u(6 /*@ 6 @*/);
  return y - 6;
}
