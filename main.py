import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
def post(p,b):
 r=u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(r) as x:return json.load(x)
 except Exception as e:return {"error":str(e)}
N=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;d=[]
 for df,dr in((1,1),(1,-1),(-1,1),(-1,-1)):
  a=f+df;c=r+dr
  if 0<=a<8 and 0<=c<8:
   j=c*4+(a-c%2)//2;g=f+2*df;h=r+2*dr;k=-1
   if 0<=g<8 and 0<=h<8:k=h*4+(g-h%2)//2
   d.append((j,k,dr))
 N.append(d)
def fr(i):
 r=i//4;return (i%4)*2+r%2,r
def ix(f,r):return r*4+(f-r%2)//2
def jumps(b,c,p,pa,ca):
 o=[]
 for a,l,dr in N[c]:
  if l<0 or (abs(p)==1 and dr!=(1 if p>0 else -1)):continue
  q=b[a]
  if q==0 or q*p>0 or b[l]:continue
  b[c]=0;b[a]=0;b[l]=p
  r=l//4
  if (p==1 and r==7)or(p==-1 and r==0):o.append((pa+(l,),ca+(a,)))
  else:
   x=jumps(b,l,p,pa+(l,),ca+(a,))
   o+=x if x else [(pa+(l,),ca+(a,))]
  b[c]=p;b[a]=q;b[l]=0
 return o
def gen(b,s):
 c=[];m=[]
 for i,p in enumerate(b):
  if p*s>0:
   c+=jumps(b,i,p,(i,),())
   for a,l,dr in N[i]:
    if not b[a] and (abs(p)==2 or dr==s):m.append(((i,a),()))
 return c or m
def ap(b,m):
 n=b[:];pa,ca=m;p=n[pa[0]];n[pa[0]]=0
 for x in ca:n[x]=0
 r=pa[-1]//4
 if p==1 and r==7:p=2
 if p==-1 and r==0:p=-2
 n[pa[-1]]=p;return n
def caps(pa):
 c=[]
 for x,y in zip(pa,pa[1:]):
  fx,rx=fr(x);fy,ry=fr(y)
  if abs(rx-ry)==2:c.append(ix((fx+fy)//2,(rx+ry)//2))
 return tuple(c)
PT=[0]*32;KT=[0]*32
for i in range(32):
 f,r=fr(i);PT[i]=r*6+(5 if r==0 else 0);KT[i]=int(8-abs(f-3.5)-abs(r-3.5))
def ev(b):
 t=0
 for i,p in enumerate(b):
  if p==1:t+=100+PT[i]
  elif p==2:t+=300+KT[i]
  elif p==-1:t-=100+PT[31-i]
  elif p==-2:t-=300+KT[31-i]
 return t
TT={};ND=[0];BG=30000;K=[[] for _ in range(128)]
def qs(b,s,a,be,nc,pl,mv=None):
 ND[0]+=1
 if ND[0]>BG:raise TimeoutError
 if nc>=40:return 0
 if mv is None:mv=gen(b,s)
 if not mv:return -9999+pl
 st=s*ev(b)
 if st>=be:return be
 if st>a:a=st
 if not mv[0][1]:return a
 for m in mv:
  v=-qs(ap(b,m),-s,-be,-a,0 if m[1] else nc+1,pl+1)
  if v>a:a=v
  if a>=be:return be
 return a
def sr(b,s,d,a,be,nc,pl):
 ND[0]+=1
 if ND[0]>BG:raise TimeoutError
 if nc>=40:return 0
 mv=gen(b,s)
 if not mv:return -9999+pl
 if d<=0:return qs(b,s,a,be,nc,pl,mv)
 k=(tuple(b),s,d);e=TT.get(k);tm=None
 if e:
  v,f,tm=e
  if f==0:return v
  if f==1 and v>=be:return v
  if f==2 and v<=a:return v
 mv.sort(key=lambda m:(m!=tm,-len(m[1]),m not in K[pl]))
 ao=a;bs=-99999;bm=None
 for m in mv:
  v=-sr(ap(b,m),-s,d-1,-be,-a,0 if m[1] else nc+1,pl+1)
  if v>bs:bs=v;bm=m
  if bs>a:a=bs
  if a>=be:
   if not m[1] and m not in K[pl]:K[pl]=[m]+K[pl][:1]
   break
 TT[k]=(bs,0 if bs>ao and bs<be else 1 if bs>=be else 2,bm)
 return bs
def root(b,s,legal,nc):
 if len(legal)==1:return legal[0]
 ms=[]
 for L in legal:
  pa=tuple(ix(ord(L[i])-97,int(L[i+1])-1) for i in range(0,len(L),2))
  ms.append((L,(pa,caps(pa))))
 best=legal[0];ND[0]=0
 for d in(2,4,6,8,10):
  try:
   nb=-99999;nbest=best
   for L,m in ms:
    v=-sr(ap(b,m),-s,d-1,-999999,999999,0 if m[1] else nc+1,1)
    if v>nb:nb=v;nbest=L
   best=nbest
  except TimeoutError:break
 return best
def bd(p):
 b=[0]*32;mp={'b':1,'B':2,'w':-1,'W':-2}
 for i,ch in enumerate(p.split()[0]):b[i]=mp.get(ch,0)
 return b
while True:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  f=g["position"].split();b=bd(g["position"]);s=1 if f[1]=="b" else -1
  lg=g["legal_moves"]
  try:mv=root(b,s,lg,int(f[2]))
  except Exception:mv=lg[0]
  g=post("/move",{"game":g["game"],"move":mv})
  if "error" in g:
   g=post("/move",{"game":g["game"],"move":lg[0]})
