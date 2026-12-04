struct s { int x; int y; };

union u {
  unsigned long a;
  struct s b;
};



void f (union u *p) 
/*@ requires take v1 = RW<union u>(p);
    ensures  take v2 = RW<union u>(p);  @*/
{
  /*@ from_bytes W<unsigned long>(p); @*/
  p->a = 0;
  /*@ to_bytes RW<unsigned long>(p); @*/
  /*@ from_bytes RW<struct s>(p); @*/
  p->b.x = 1;
  p->b.y = 1;
  /*@ to_bytes RW<struct s>(p); @*/
}
