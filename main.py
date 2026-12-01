import json as j,os,sys,urllib.request as r,urllib.error as e
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit()
def P(p,b):
 q=r.Request(E+p,data=j.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with r.urlopen(q) as s:return j.load(s)
 except e.HTTPError as x:sys.exit(f"{p}:{x.code}")
N=[]
for i in range(32):
 a,b=divmod(i,4);f=2*b+(a&1);d=[]
 for c,g in((1,1),(1,-1),(-1,1),(-1,-1)):
  h,k=a+c,f+g
  if 0<=h<8 and 0<=k<8:
   m=4*h+(k-(h&1))//2;u=4*(a+2*c)+((f+2*g)-((a+2*c)&1))//2 if 0<=a+2*c<8 and 0<=f+2*g<8 else -1;d.append((m,u))
 N.append(d)
def J(B,i,s,p,t,o):
 q=B[i];a=i>>2;f=1 if s>0 else -1;d=0
 for m,l in N[i]:
  if l<0 or B[l] or B[m]*s>=0:continue
  if abs(q)==1 and (m>>2)-a!=f:continue
  d=1;v=B[m];B[m]=0;B[i]=0;B[l]=q;p.append(l);t.append(m)
  if abs(q)==1 and (l>>2)==(7 if s>0 else 0):
   B[l]=2*s;o.append((tuple(p),tuple(t)));B[l]=q
  elif not J(B,l,s,p,t,o):o.append((tuple(p),tuple(t)))
  p.pop();t.pop();B[l]=0;B[m]=v;B[i]=q
 return d
def Mv(B,s):
 c=[];q=[]
 for i,p in enumerate(B):
  if p*s>0:
   a=i>>2;f=1 if s>0 else -1;w=abs(p)==1;u=0
   for m,l in N[i]:
    if l>=0 and not B[l] and B[m]*s<0 and (not w or (m>>2)-a==f):u=1;break
   if u:J(B,i,s,[i],[],c)
   else:
    for m,l in N[i]:
     if not B[m] and (not w or (m>>2)-a==f):q.append(((i,m),()))
 return c or q
def Ev(B):
 s=0;n=0
 for i,p in enumerate(B):
  a=i>>2
  if p==1:s+=100+3*a+(6 if i<4 else 0);n+=1
  elif p==2:s+=175+(2 if 2<=a<=5 else 0);n+=1
  elif p==-1:s-=100+3*(7-a)+(6 if i>27 else 0);n+=1
  elif p==-2:s-=175+(2 if 2<=a<=5 else 0);n+=1
 return s+s*(24-n)//48
def A(B,m):
 p,t=m;v=B[p[0]];B[p[0]]=0
 for x in t:B[x]=0
 if abs(v)==1 and (p[-1]>>2)==(7 if v>0 else 0):v=2 if v>0 else -2
 B[p[-1]]=v
T={};K=[0]*256;H={};n=0
class St(Exception):pass
def Sr(B,s,d,a,b,c,y):
 global n;n+=1
 if n>20000:raise St
 if c>=40:return 0
 t=None;k=None
 if d>0:
  k=(tuple(B),s);t=T.get(k)
  if t and t[0]>=d:
   if t[2]==0:return t[1]
   if t[2]==1 and t[1]>=b:return t[1]
   if t[2]==2 and t[1]<=a:return t[1]
 M=Mv(B,s)
 if not M:return-100000-d
 if d<=0:
  M=[m for m in M if m[1]]
  if not M:return Ev(B)*s
 z=t[3] if t else None;w=-10**9;g=M[0];A2=a
 k1=K[y*2] if y<128 else 0;k2=K[y*2+1] if y<128 else 0
 def o(m):
  p,q=m;v=0
  for x in q:v+=abs(B[x])*100
  if abs(B[p[0]])==1 and (p[-1]>>2)==(7 if s>0 else 0):v+=50
  if m==k1:v+=9000
  elif m==k2:v+=8000
  else:v+=H.get((p[0],p[-1]),0)
  return-v
 M.sort(key=o)
 if z in M:M.remove(z);M.insert(0,z)
 for m in M:
  p,q=m;v=[B[p[0]]]+[B[x] for x in q]+[B[p[-1]]];A(B,m)
  x=-Sr(B,-s,d-1,-b,-A2,0 if q else c+1,y+1)
  B[p[-1]]=v[-1]
  for t2,s2 in zip(q,v[1:-1]):B[t2]=s2
  B[p[0]]=v[0]
  if x>w:w=x;g=m
  if x>A2:A2=x
  if A2>=b:
   if not q and y<128:
    if K[y*2]!=m:K[y*2+1]=K[y*2];K[y*2]=m
    H[(p[0],p[-1])]=H.get((p[0],p[-1]),0)+(1<<d)
   break
 if d>0:T[k]=(d,w,2 if w<=a else 1 if w>=b else 0,g)
 return w
def Bm(B,s,c):
 global n
 M=Mv(B,s)
 if not M:return None,-100000
 if len(M)==1:return M[0],0
 n=0;T.clear();w=M[0];v=0;d=1;o=list(B)
 try:
  while 1:
   u=None;a=-10**9
   for m in M:
    p,q=m;z=[B[p[0]]]+[B[x] for x in q]+[B[p[-1]]];A(B,m)
    x=-Sr(B,-s,d-1,-10**9,-a,0 if q else c+1,1)
    B[p[-1]]=z[-1]
    for t2,s2 in zip(q,z[1:-1]):B[t2]=s2
    B[p[0]]=z[0]
    if x>a:a=x;u=m
   if u:w=u;v=a;M.remove(w);M.insert(0,w)
   d+=1
 except St:pass
 finally:B[:]=o
 return w,v
F="abcdefgh"
def Q(i):
 a=i>>2;return F[2*(i&3)+(a&1)]+str(a+1)
while 1:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  p=g["position"].split();B=[0]*32
  for i,h in enumerate(p[0]):B[i]={"b":1,"B":2,"w":-1,"W":-2}.get(h,0)
  s=1 if p[1]=="b" else -1
  m,_=Bm(B,s,int(p[2]))
  if m is None:g=P("/resign",{"game":g["game"]});break
  g=P("/move",{"game":g["game"],"move":"".join(Q(i) for i in m[0])})
 print(f"game {g['game']}: {g['outcome']} by {g['reason']} vs {g.get('opponent_name')} ({g.get('opponent_rating')})",file=sys.stderr)
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
