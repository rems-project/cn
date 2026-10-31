/* Integer aliases must reach the exit oracle, including owned pre-state values. */
int wrong_increment(int *p)
/*@ requires take before = RW<int>(p);
             before < MAXi32();
    ensures take after = RW<int>(p);
            after == before + 1;
            return == after; @*/
{
  return *p;
}

/* _Bool storage is exported as the logical Bool, with no range constraint of
   its own: Austen's exit oracle must reject a byte that is neither 0 nor 1. */
void invalid_boolean(_Bool *p)
/*@ requires take before = RW<_Bool>(p);
    ensures take after = RW<_Bool>(p); @*/
{
  *(unsigned char *)p = 2;
}

struct width_flagged {
  int x;
  _Bool flag;
};

void invalid_boolean_member(struct width_flagged *p)
/*@ requires take before = RW<struct width_flagged>(p);
    ensures take after = RW<struct width_flagged>(p); @*/
{
  *(unsigned char *)&p->flag = 2;
}

/* A scalar _Bool return is read at its integer type and must reach the
   postcondition. */
_Bool wrong_boolean(_Bool x)
/*@ ensures return == x; @*/
{
  return !x;
}

struct width_flagged wrong_flagged(struct width_flagged value)
/*@ ensures return == value; @*/
{
  value.flag = !value.flag;
  return value;
}
