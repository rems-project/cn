/* CN's frontend always defines CN_MODE and DEBUG. Austen must compile the
   target with the same macros, or it tests a body the specification was not
   written for. */
int f(int x)
/*@ ensures return == 1; @*/
{
#if defined(CN_MODE) && defined(DEBUG)
  return 1;
#else
  return 0;
#endif
}
