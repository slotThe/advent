#include <stdio.h>

int main() {
  char c; FILE *f=fopen("../inputs/day01.txt","r");
  while((c=fgetc(f))!=EOF)printf("%c",c);
  fclose(f);
}
