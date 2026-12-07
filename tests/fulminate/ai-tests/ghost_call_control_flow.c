/* Calls with ghost arguments after and inside loops, under case and default labels,
   under a user label and in the header of a for loop: each gets exactly one frame. */
int foo(int p)
/*@ requires cn_ghost integer n; p == n; ensures return == p; @*/
{
  return p;
}

int after_loops(void)
{
  int t = 0;
  int i = 0;
  while (i < 3) {
    i += 1;
  }
  do {
    i += 1;
  } while (i < 6);
  for (int j = 0; j < 2; j++) {
    t += 1;
  }
  t = foo(6 /*@ 6 @*/);
  return t;
}

int inside_loops(void)
{
  int t = 0;
  for (int i = 0; i < 3; i++) {
    for (int j = 0; j < 2; j++) {
      t = foo(5 /*@ 5 @*/);
    }
    t = foo(6 /*@ 6 @*/);
  }
  return t;
}

int in_loop_headers(void)
{
  int t = 0;
  int i = 0;
  for (int k = foo(0 /*@ 0 @*/); k < foo(3 /*@ 3 @*/); k += foo(1 /*@ 1 @*/)) {
    t += 2;
  }
  do {
    i += 1;
  } while (foo(i /*@ i @*/) < 3);
  while (foo(i /*@ i @*/) < 5) {
    i += 1;
  }
  return t + i - 5;
}

int under_labels(int i)
{
  int t = 0;
  switch (i) {
    case 0:
      t = foo(5 /*@ 5 @*/);
    case 1:
      t = 1;
      t = foo(6 /*@ 6 @*/);
      break;
    default:
      t = foo(7 /*@ 7 @*/);
  }
  goto out;
out:
  t += foo(1 /*@ 1 @*/);
  return t;
}

int main(void)
{
  return after_loops() - 6 + inside_loops() - 6 + in_loop_headers() - 6 + under_labels(0) - 7
         + under_labels(2) - 8;
}
