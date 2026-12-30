/* pauses.c AREA-HEIGHT PLAN...: letters from the X server, each timed until the pixels of the screen's top change. In C, so that no collection
   of the measuring program's own is in it. A PLAN is LETTERS,GAP-MS,REST-MS: rest first, then so many letters with a gap of that to twice that. Every 250th
   key is Enter, as after a paragraph. A line for each key. */
#include <X11/Xlib.h>
#include <X11/Xutil.h>
#include <X11/keysym.h>
int XTestFakeKeyEvent(Display*,unsigned,int,unsigned long);  /* its header is often not installed */
#include <X11/extensions/XShm.h>
#include <sys/shm.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
static double now(void){struct timespec t;clock_gettime(CLOCK_REALTIME,&t);return t.tv_sec*1e3+t.tv_nsec/1e6;}
static void rest(double ms){struct timespec t={(long)(ms/1000),(long)((ms-1000*(long)(ms/1000))*1e6)};nanosleep(&t,0);}
int main(int n,char**a){
  Display*d=XOpenDisplay(0);Window r=DefaultRootWindow(d);int h=atoi(a[1]),w=990;
  XShmSegmentInfo s;XImage*i=XShmCreateImage(d,DefaultVisual(d,0),DefaultDepth(d,0),ZPixmap,0,&s,w,h);
  size_t size=i->bytes_per_line*h;s.shmid=shmget(IPC_PRIVATE,size,IPC_CREAT|0600);s.shmaddr=i->data=shmat(s.shmid,0,0);s.readOnly=False;
  XShmAttach(d,&s);XSync(d,0);shmctl(s.shmid,IPC_RMID,0);char*b=malloc(size);
  KeyCode c[6],enter=XKeysymToKeycode(d,XK_Return);for(int k=0;k<6;k++){char t[2]={"etaoin"[k],0};c[k]=XKeysymToKeycode(d,XStringToKeysym(t));}
  int k=0;
  for(int p=2;p<n;p++){int m;double g,q;sscanf(a[p],"%d,%lf,%lf",&m,&g,&q);rest(q);
    for(int j=0;j<m;j++,k++){
      KeyCode x=k%250==249?enter:c[k%6];XShmGetImage(d,r,i,0,0,AllPlanes);memcpy(b,i->data,size);double t=now(),e;
      XTestFakeKeyEvent(d,x,1,0);XTestFakeKeyEvent(d,x,0,0);XSync(d,0);
      do{XShmGetImage(d,r,i,0,0,AllPlanes);e=now()-t;}while(!memcmp(b,i->data,size)&&e<3000);
      printf("%s %d %d %.0f %.1f\n",x==enter?"enter":"key",p-2,j,t,e);fflush(stdout);rest(g*(1+drand48()));}}
  return 0;}
