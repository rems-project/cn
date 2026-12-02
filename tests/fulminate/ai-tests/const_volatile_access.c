/* Accesses through pointers to const and volatile objects: the runtime takes the
   address of the accessed object whatever its qualifiers. */
int read_once(const volatile int *p)
{
  return *p;
}

int main(void)
{
  const int c = 3;
  volatile int v = 4;
  int x = 5;
  return read_once(&c) + read_once(&v) + read_once(&x) + v - 16;
}
