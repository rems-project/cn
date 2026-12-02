/* Functions without a specification around calls with ghost arguments: a call to one
   leaves no ghost frame behind, whether it is made in the arguments of a ghost call,
   by the function that takes the ghost arguments, or on its own. */
int id(int p)
{
  return p;
}

int foo(int p)
/*@ requires cn_ghost integer n; p == n; ensures return == p; @*/
{
  return id(p);
}

int no_ghost_parameters(int p)
/*@ ensures return == p; @*/
{
  return id(p);
}

int main(void)
{
  int y = foo(id(6) /*@ 6 @*/);
  int z = id(no_ghost_parameters(id(1)));
  int w = foo(no_ghost_parameters(2) /*@ 2 @*/);
  return y - 6 + z - 1 + w - 2;
}
