import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
D=[1,1,-1,-1];V=[-1,1,-1,1]
S=[[-1]*4 for _ in range(32)];P=[[-1]*4 for _ in range(32)]
A=[0,0,2,4,7,11,16,0];M=[0]*32;K=[0]*32
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1);m=A[r]+3*(1<r<6 and 1<f<6)-(f%7<1)
 if r==0:m+=8*(f%4==2)+4*(f==4)
 M[q]=m;K[q]=3*(min(f,7-f)+min(r,7-r))-6
 for d in range(4):
  a=r+D[d];b=f+V[d]
  if 0<=a<8 and 0<=b<8:S[q][d]=a*4+b//2
  a+=D[d];b+=V[d]
  if 0<=a<8 and 0<=b<8:P[q][d]=a*4+b//2
T={};C=[4026531840,15];J=-100001;W=[0]
def pc(x):return bin(x).count("1")
def ls(x):return(x&-x).bit_length()-1
class G:
 def __init__(s,b,w,k,t,q,p):
  s.b,s.w,s.k,s.t,s.q,s.p=b,w,k,t,q,p;s.n=s.l=s.a=0;s.h=[0]*2048;s.u=[]
 def jp(s,q,a,g,f,l,o,e,n,L,h):
  y=0
  for d in range(f,l+1):
   z=P[q][d]
   if z<0 or o>>z&1:continue
   v=S[q][d]
   if not e>>v&1:continue
   y=1;t=n|1<<v
   if not g and C[s.t]>>z&1:s.m.append((a,z,t,1));L is not None and L.append(h+[z])
   else:s.jp(z,a,g,f,l,o&~(1<<v),e&~(1<<v),t,L,h+[z] if L is not None else None)
  if not y and n:s.m.append((a,q,n,0));L is not None and L.append(h)
 def gn(s,L=None):
  L=[] if L is None else L;u=s.b if s.t==0 else s.w;e=s.w if s.t==0 else s.b;o=u|e;w=C[s.t];z=0 if s.t==0 else 2;s.m=[]
  while u:
   q=ls(u);u&=u-1;g=s.k>>q&1;s.jp(q,q,g,0 if g else z,3 if g else z+1,o&~(1<<q),e,0,L,[q] if L is not None else None)
  if s.m:return s.m
  u=s.b if s.t==0 else s.w
  while u:
   q=ls(u);u&=u-1;g=s.k>>q&1
   for d in range(0 if g else z,4 if g else z+2):
    t=S[q][d]
    if t>=0 and not o>>t&1:s.m.append((q,t,0,1 if not g and w>>t&1 else 0));L is not None and L.append([q,t])
  return s.m
 def ev(s):
  a=c=0
  for u,o in((s.b,1),(s.w,-1)):
   while u:
    q=ls(u);u&=u-1;g=s.k>>q&1;j=q if o>0 else 31-q
    if g:a+=o*130;c+=o*K[j]
    else:a+=o*100;c+=o*M[j]
  n=pc(s.b)+pc(s.w);v=a+c+a*(24-n)//96
  return v if s.t==0 else -v
 def mk(s,m):
  f,t,c,w=m;s.u.append((s.b,s.w,s.k,s.t,s.q,s.p));g=s.k>>f&1
  if s.t==0:s.b=s.b^1<<f|1<<t;s.w&=~c
  else:s.w=s.w^1<<f|1<<t;s.b&=~c
  n=s.k&~c
  if g:n^=1<<f|1<<t
  elif w:n|=1<<t
  s.k=n;s.q=0 if c else s.q+1;s.t^=1;s.p+=1
 def um(s):s.b,s.w,s.k,s.t,s.q,s.p=s.u.pop()
 def od(s,v,p,t):
  v.sort(key=lambda m:600 if t and m==t else 500+pc(m[2])<<2+pc(m[2]&s.k) if m[2] else 400 if m[3] else s.h[s.t*1024+m[0]*32+m[1]],reverse=True)
 def se(s,d,a,b,p):
  s.n+=1;W[0]+=1
  if s.l and s.n>=s.l:s.a=1;return 0
  if s.q>=40:return 0
  v=s.gn()
  if not v:return-100000+p
  if s.p>=400:return 0
  if d<=0 and not v[0][2]:return s.ev()
  e=400-s.p;z=(s.b,s.w,s.k,s.t,s.q,e*(e<=128));n=T.get(z);t=None
  if n:
   x,g,o,m=n
   if x>=d:
    r=o-p if o>99900 else o+p if o<-99900 else o
    if g==1 or g==2 and r>=b or g==3 and r<=a:return r
   t=m
  s.od(v,p,t);a0=a;B=J;Y=v[0]
  for m in v:
   s.mk(m);r=-s.se(d-1,-b,-a,p+1);s.um()
   if s.a:return 0
   if r>B:B=r;Y=m
   if r>a:a=r
   if a>=b:
    if not m[2] and not m[3]:s.h[s.t*1024+m[0]*32+m[1]]+=d*d+1
    break
  o=B+p if B>99900 else B-p if B<-99900 else B
  T[z]=(d,3 if B<=a0 else 2 if B>=b else 1,o,Y)
  return B
 def rt(s,x,b):
  L=[];v=s.gn(L)
  if len(v)==1:return v[0],L[0]
  o=[*range(len(v))];B=v[0];H=L[0];c=[0]*len(v)
  for d in range(1,x+1):
   s.l=0 if d==1 else b;s.a=0;a=J
   for i in o:
    s.mk(v[i]);c[i]=-s.se(d-1,J,-a,1);s.um()
    if s.a:break
    if c[i]>a:a=c[i]
   if s.a:break
   o.sort(key=lambda i:-c[i]);B=v[o[0]];H=L[o[0]]
   if c[o[0]]>=99872:break
  return B,H
def ps(z):
 p=z.split();b=w=k=0
 for i,ch in enumerate(p[0]):
  if ch in"bB":b|=1<<i
  elif ch in"wW":w|=1<<i
  if ch.isupper():k|=1<<i
 return b,w,k,p[1]!="b",int(p[2])
def pt(p,b):return json.load(u.urlopen(u.Request(E+p,data=json.dumps(b).encode())))
Z=[chr(97+(q&3)*2+(q>>2&1))+str((q>>2)+1)for q in range(32)]
while True:
 g=pt("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b,w,k,t,q=ps(g["position"]);e=G(b,w,k,t,q,g["plies"]);N=min([4000,3000,2000,1000][min(g["plies"]//60,3)],[4000,2500,1500,800][min(W[0]//600000,3)])
  m,h=e.rt(12,N)
  g=pt("/move",{"game":g["game"],"move":"".join(Z[s] for s in h)})
