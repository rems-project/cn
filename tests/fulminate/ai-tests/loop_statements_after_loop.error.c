// A CN statement after a loop that does not hold there fails at its own
// place, once the loop has run (not before the first test of the condition).

int after_loop(int n)
/*@ requires 0 < n; n < 100; ensures return == 0; @*/
{
  int i = n;
  while (i > 0)
  /*@ inv 0 <= i; i <= n; {n} unchanged; @*/
  {
    i = i - 1;
  }
  /*@ assert(i == n); @*/
  return i;
}

int main(void)
/*@ ensures return == 0; @*/
{
  return after_loop(3);
}
