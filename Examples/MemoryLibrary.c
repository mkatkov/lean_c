#include <stddef.h>

int leanc_memcmp(const void *p1, const void *p2, size_t p3) {
  size_t t4;
  int t5;
  {
    t4 = 0UL;
    for (;;) {
      if ((t4 < p3)) {
        {
          t5 = (((int)(*(((const unsigned char *)p1) + ((size_t)t4)))) - ((int)(*(((const unsigned char *)p2) + ((size_t)t4)))));
          if (t5) {
            return t5;
          } else {
            ;
          }
        }
      } else {
        return ((int)0UL);
      }
      t4 = (t4 + 1UL);
    }
  }
}

void *leanc_memchr(const void *p1, int p2, size_t p3) {
  size_t t4;
  {
    t4 = 0UL;
    for (;;) {
      if ((t4 < p3)) {
        if ((((int)(*(((const unsigned char *)p1) + ((size_t)t4)))) == ((int)((unsigned char)p2)))) {
          return ((void *)(((const unsigned char *)p1) + ((size_t)t4)));
        } else {
          ;
        }
      } else {
        return ((void *)0UL);
      }
      t4 = (t4 + 1UL);
    }
  }
}

void *leanc_memset(void *p7, int p8, size_t p9) {
  unsigned char *t1;
  int t3;
  size_t t2;
  size_t t4;
  {
    {
      t1 = ((unsigned char *)p7);
      {
        t3 = ((int)p8);
        {
          t4 = p9;
          {
            t2 = 0UL;
            for (;;) {
              if ((t2 < t4)) {
                (*(t1 + ((size_t)t2))) = ((unsigned char)t3);
              } else {
                break;
              }
              t2 = (t2 + 1UL);
            }
          }
        }
      }
    }
    return t1;
  }
}

void *leanc_memcpy(void *p7, const void *p8, size_t p9) {
  unsigned char *t1;
  const unsigned char *t2;
  size_t t3;
  size_t t4;
  {
    {
      t1 = ((unsigned char *)p7);
      {
        t2 = ((const unsigned char *)p8);
        {
          t4 = p9;
          {
            t3 = 0UL;
            for (;;) {
              if ((t3 < t4)) {
                (*(t1 + ((size_t)t3))) = (*(t2 + ((size_t)t3)));
              } else {
                break;
              }
              t3 = (t3 + 1UL);
            }
          }
        }
      }
    }
    return t1;
  }
}

void *leanc_memmove(void *p7, const void *p8, size_t p9) {
  unsigned char *t1;
  const unsigned char *t2;
  size_t t3;
  size_t t4;
  {
    {
      t1 = ((unsigned char *)p7);
      {
        t2 = ((const unsigned char *)p8);
        {
          t4 = p9;
          {
            {
              t3 = 0UL;
              for (;;) {
                if ((t3 < t4)) {
                  if ((t1 == (t2 + ((size_t)t3)))) {
                    break;
                  } else {
                    ;
                  }
                } else {
                  {
                    t3 = 0UL;
                    break;
                  }
                }
                t3 = (t3 + 1UL);
              }
            }
            if (t3) {
              {
                t3 = 0UL;
                for (;;) {
                  if ((t3 < t4)) {
                    (*(t1 + ((size_t)((t4 - 1UL) - t3)))) = (*(t2 + ((size_t)((t4 - 1UL) - t3))));
                  } else {
                    break;
                  }
                  t3 = (t3 + 1UL);
                }
              }
            } else {
              {
                t3 = 0UL;
                for (;;) {
                  if ((t3 < t4)) {
                    (*(t1 + ((size_t)t3))) = (*(t2 + ((size_t)t3)));
                  } else {
                    break;
                  }
                  t3 = (t3 + 1UL);
                }
              }
            }
          }
        }
      }
    }
    return t1;
  }
}

size_t leanc_consume_record(void *p8, int p9, size_t p10) {
  unsigned char *t1;
  size_t t2;
  int t3;
  size_t t4;
  unsigned char *t5;
  size_t t6;
  void *t7;
  {
    {
      t1 = ((unsigned char *)p8);
      {
        t3 = p9;
        {
          t4 = p10;
          {
            t7 = leanc_memchr(t1, t3, t4);
            if ((!t7)) {
              t6 = t4;
            } else {
              {
                {
                  t2 = 0UL;
                  for (;;) {
                    if ((t2 < t4)) {
                      if ((((unsigned char *)t7) == (t1 + ((size_t)t2)))) {
                        break;
                      } else {
                        ;
                      }
                    } else {
                      break;
                    }
                    t2 = (t2 + 1UL);
                  }
                }
                if ((t2 < t4)) {
                  {
                    t2 = (t2 + 1UL);
                    {
                      t5 = (t1 + ((size_t)t2));
                      {
                        t4 = (t4 - t2);
                        {
                          leanc_memmove(t1, t5, t4);
                          {
                            t6 = t4;
                            {
                              t1 = (t1 + ((size_t)t4));
                              {
                                t4 = t2;
                                {
                                  t3 = 0;
                                  leanc_memset(t1, t3, t4);
                                }
                              }
                            }
                          }
                        }
                      }
                    }
                  }
                } else {
                  t6 = t4;
                }
              }
            }
          }
        }
      }
    }
    return t6;
  }
}
