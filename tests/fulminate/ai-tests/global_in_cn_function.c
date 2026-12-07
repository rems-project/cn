/* A global named only in the body of a CN function still needs its accessor. */
struct pool {
  int n;
};

struct pool hp;

/*@ function (pointer) hp_ptr () { &hp } @*/

int f(struct pool *p)
/*@ requires ptr_eq(p, hp_ptr()); take P = RW<struct pool>(p);
    ensures take P2 = RW<struct pool>(p); return == P.n; @*/
{
  return p->n;
}

int main(void)
{
  hp.n = 3;
  return f(&hp) == 3 ? 0 : 1;
}
