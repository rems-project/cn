/* A struct member with an alignment specifier: the generated CN version of the struct
   must not copy the specifier. */
struct lk {
  _Alignas(4) unsigned short owner;
  unsigned short next;
};

int f(struct lk *p)
/*@ requires take L = RW<struct lk>(p);
    ensures take L2 = RW<struct lk>(p); return == L.owner; @*/
{
  return p->owner;
}

int main(void)
{
  struct lk l = { 5, 6 };
  return f(&l) == 5 ? 0 : 1;
}
