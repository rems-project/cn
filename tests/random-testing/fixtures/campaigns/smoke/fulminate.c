// The entry and exit contracts of the roots hold. Only Fulminate checks
// the precondition of the nested call.
static int read_zero(int *p)
/*@ requires take x = RW<int>(p); x == 0;
    ensures take y = RW<int>(p); y == x; return == x; @*/
{
  return *p;
}

int read_valid(int *p)
/*@ requires take x = RW<int>(p); x == 0;
    ensures take y = RW<int>(p); y == x; return == x; @*/
{
  return read_zero(p);
}

int read_invalid(int *p)
/*@ requires take x = RW<int>(p); x == 1;
    ensures take y = RW<int>(p); y == x; return == x; @*/
{
  return read_zero(p);
}

// The value is zero, but the caller has no ownership to transfer.
static int unowned;

int read_unowned(void)
/*@ requires true; ensures return == 0; @*/
{
  return read_zero(&unowned);
}
