struct pair {
  unsigned long long a, b, c, d, e, f, g, h, i, j, k, l;
};
union u {
  struct pair p;
};
struct s {
  union u u;
};

int f(int a)
/*@ requires true; ensures return == a; @*/
{
  return a;
}
