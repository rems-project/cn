/* Ghost arguments passed through a function pointer to a function that takes none. */
int bar(int p)
{
  return p;
}

int main(void)
{
  int (*fp)(int) = bar;
  int y = fp(6 /*@ 2, 4 @*/);
  return y - 6;
}
