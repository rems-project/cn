// CN statements are checked where they are written, whichever label Core puts
// them in: in a loop body (with or without an invariant), under a case label,
// and after a loop.  Before the fix, a loop's label (its body and a copy of
// what follows the loop) was collected into the loop's invariant and run before
// every test of the condition, so the assert after the loop failed on the first
// test, and statements under a case label were not emitted at all.

int after_loop(int n)
/*@ requires 0 <= n; n < 100; ensures return == 0; @*/
{
  int i = n;
  while (i > 0)
  /*@ inv 0 <= i; i <= n; {n} unchanged; @*/
  {
    /*@ assert(i > 0); @*/
    i = i - 1;
  }
  /*@ assert(i == 0); @*/
  return i;
}

int no_invariant(int n)
/*@ requires 0 <= n; n < 100; ensures return == n; @*/
{
  int i = 0, k = 0;
  for (i = 0; i < n; i = i + 1) {
    /*@ assert(i < n); @*/
    k = k + 1;
  }
  switch (n) {
    case 2: { /*@ assert(k == 2); @*/ break; }
    default: break;
  }
  /*@ assert(k == n); @*/
  return k;
}

int main(void)
/*@ ensures return == 0; @*/
{
  if (after_loop(3) != 0) return 1;
  if (no_invariant(2) != 2) return 2;
  return 0;
}
