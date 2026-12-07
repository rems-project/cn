/* Two mistakes that must not cancel out: bar is passed a ghost argument it does not
   take, and the call to foo in its arguments omits the one foo needs. */
int foo(int p)
/*@ requires cn_ghost integer n; p == n; ensures return == p; @*/
{
  return p;
}

int bar(int p)
/*@ ensures return == p; @*/
{
  return p;
}

int main(void)
{
  int y = bar(foo(6) /*@ 6 @*/);
  return y - 6;
}
