#include<stdio.h>
#include<string.h>
#define mod(x,y) ((((x)%(y))+(y))%(y))
int main() {
  FILE *f=fopen("../inputs/day02.txt","r"); fseek(f,0,SEEK_END); int n=ftell(f)-1;
  char in[n+1]; fseek(f,0,SEEK_SET); fread(in,1,n,f); in[n]=0; fclose(f);
  char *cs="roygbv",*p=cs; int one=0;
  for(int i=0;i<n;i++){char*c=strchr(cs,in[i]); one+=1+mod(c-p-1,6); p=c;}
  printf("%d %d\n",one,n*6-5);
}
