struct s { 
  unsigned int x; 
  unsigned int y; 
};

union u {
  unsigned long a;
  struct s b;
};



unsigned long f (union u *p) 
/*@ requires take v1 = W<union u>(p);
    ensures  take v2 = RW<union u>(p);  
             return == 4294967296;
@*/
{
  /*@ from_bytes W<struct s>(p); @*/
  p->b.x = 0;
  p->b.y = 1;
  /*@ to_bytes RW<struct s>(p); @*/
  /*@ from_bytes RW<unsigned long>(p); @*/
  unsigned long ret = p->a;
  p->a = 123456789;
  /*@ to_bytes RW<unsigned long>(p); @*/
  return ret;
}


int main () {
  union u uv;
  unsigned int ret = f(&uv);
  return 0;
}
