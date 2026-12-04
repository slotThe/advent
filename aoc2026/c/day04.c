#include<assert.h>
#include<string.h>
#include<stdio.h>

int solve(char *x, int nx) {
  for(int n=1;n<=nx;n++){
    int v=1;
    for(int i=0;i<n;i++){char c='?'; for(int k=i;k<nx;k+=n){if(c=='?')c=x[k]; v&=(x[k]=='?'||c==x[k]);}}
    if(v)return n;
  }
  return -1;
}

int main() {
  FILE *f=fopen("../inputs/day04.txt","r"); char*inp; int one=0,n=0; size_t _;getdelim(&inp,&_,'\0',f);
  char *x=strtok(inp,"\n");
  while(x){int nx=strlen(x); one+=solve(x,nx); memmove(inp+n,x,nx); n+=nx; x=strtok(NULL,"\n");}
  assert(7909==one); printf("%d\n",one);
  int two=solve(inp,n); assert(1989==two); printf("%d\n",two);
}
