#include <stdio.h>
int static_answer(void);
int dynamic_answer(void);
int main(void) {
  printf("%d %s\n", static_answer() + dynamic_answer(), TOOL);
  return 0;
}
