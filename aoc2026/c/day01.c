#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct{int v,c;}Cnt;

int comp(const void *a, const void *b) {
  int x=(*(Cnt*)a).c; int y=(*(Cnt*)b).c; return (x<y)-(x>y);
}

int main() {
  FILE *f=fopen("../inputs/day01.txt","r"); int i,inp[1000]={}; Cnt cnt[1000]={};
  while((fscanf(f,"%d\n",&i))==1)inp[i]++;
  int n; for(i=0;i<1000;i++)if(inp[i])cnt[n++]=(Cnt){i,inp[i]};
  qsort(cnt,n,sizeof(Cnt),comp);
  int k=1;for(i=0;i<3;i++)k*=cnt[i].v    ; assert(147517440==k); printf("%d " ,k);
      k=1;for(i=0;i<3;i++)k*=cnt[n-1-i].v; assert(333520242==k); printf("%d\n",k);
}
