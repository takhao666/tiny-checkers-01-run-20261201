import json,os,sys,urllib.request as u
U=os.environ.get("MAKEFUN_ENV_URL")or sys.exit("no env")
F=[(i%4)*2+(i//4)%2 for i in range(32)];R=[i//4 for i in range(32)]
N=[chr(97+F[i])+str(R[i]+1) for i in range(32)];D={n:i for i,n in enumerate(N)}
def S(r,f):return -1 if r<0 or r>7 or f<0 or f>7 or(r+f)%2 else r*4+(f-r%2)//2
J=[[]for _ in range(32)];T=[[]for _ in range(32)]
for i in range(32):
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  m=S(R[i]+dr,F[i]+df);l=S(R[i]+2*dr,F[i]+2*df)
  if m>=0 and l>=0:J[i].append((m,l,dr))
  if m>=0:T[i].append((m,dr))
K=260;LIM=26000;C=0;TT={};H={}
class X(Exception):pass
def _j(b,s,i,v,p,o,sd,J=J,R=R):
 h=0
 for m,l,dr in J[i]:
  q=b[m]
  if q and not b[l]and(q>2 if sd==0 else q<3)and(v&1==0 or dr==1-sd*2):
   h=1;c=bytearray(b);c[i]=0;c[m]=0;w=v
   if v==1 and R[l]==7:w=2
   if v==3 and R[l]==0:w=4
   c[l]=w
   if w!=v:o.append(p+(l,))
   else:_j(bytes(c),s,l,w,p+(l,),o,sd)
 if not h and len(p)>1:o.append(p)
def gen(b,s,c=0,J=J,T=T):
 p=(1,2)if s==0 else(3,4);o=[]
 for i,v in enumerate(b):
  if v in p:_j(b,s,i,v,(i,),o,s)
 if o:return o
 if c:return[]
 m=[]
 for i,v in enumerate(b):
  if v in p:
   for l,dr in T[i]:
    if not b[l]and(v&1==0 or dr==1-s*2):m.append((i,l))
 return m
def ap(b,m,R=R,F=F):
 c=bytearray(b);v=c[m[0]];c[m[0]]=0
 for a,z in zip(m,m[1:]):
  if abs(R[z]-R[a])==2:
   q=(R[a]+R[z])//2;c[q*4+(((F[a]+F[z])//2-q%2)//2)]=0
 if v==1 and R[m[-1]]==7:v=2
 if v==3 and R[m[-1]]==0:v=4
 c[m[-1]]=v;return bytes(c)
def ev(b,R=R,F=F):
 s=0;n=0
 for i,v in enumerate(b):
  if v==1:s+=100+R[i]*R[i]+4*R[i]+(2 if F[i] in(3,4)else 0);n+=1
  elif v==2:s+=K+6-abs(F[i]-3)-abs(R[i]-3);n+=1
  elif v==3:s-=100+(7-R[i])*(7-R[i])+4*(7-R[i])+(2 if F[i] in(3,4)else 0);n+=1
  elif v==4:s-=K+6-abs(F[i]-3)-abs(R[i]-3);n+=1
 return s*(100+(24-n)*2)//100
def neg(b,s,d,a,be,pl,c,R=R):
 global C;C+=1
 if C>LIM:raise X
 k=(b,s,c);e=TT.get(k);a0=a
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:be=min(be,e[1])
  if a>=be:return e[1]
 if d<=0:
  m=gen(b,s)
  if not m:return pl-100000
  if abs(R[m[0][1]]-R[m[0][0]])<2:return(ev(b)if s==0 else-ev(b))+3*(len(m)-7)+8
 else:
  m=gen(b,s)
  if not m:return pl-100000
 bm=None;bs=-10**9;fl=2
 if e and e[3] in m:m.remove(e[3]);m.insert(0,e[3])
 if len(m)>1:m.sort(key=lambda x:(-(abs(R[x[1]]-R[x[0]])==2),-len(x),-H.get(x,0)))
 for j,x in enumerate(m):
  q=0 if abs(R[x[1]]-R[x[0]])==2 else c+1
  if q>=40:v=0
  else:
   w=(-a-1,-a)if j else(-be,-a)
   v=-neg(ap(b,x),1-s,d-1,w[0],w[1],pl+1,q)
   if j and a<v<be:v=-neg(ap(b,x),1-s,d-1,-be,-a,pl+1,q)
  if v>bs:bs=v;bm=x
  if bs>a:a=bs
  if a>=be:
   H[x]=H.get(x,0)+d*d;fl=1;break
 else:fl=2 if bs<=a0 else 0
 TT[k]=(d,bs,fl,bm);return bs
def choose(pos,legal):
 global C,TT
 f=pos.split()
 b=bytes((0 if c=='.' else 1 if c=='b' else 2 if c=='B' else 3 if c=='w' else 4)for c in f[0])
 s=0 if f[1]=='b' else 1
 n=int(f[2])
 mv=[tuple(D[q]for q in(m[i:i+2]for i in range(0,len(m),2)))for m in legal]
 if len(mv)==1:return legal[0]
 C=0;best=mv[0]
 for d in range(1,11):
  try:
   nb=None;ns=-10**9
   mv.sort(key=lambda x:x!=best)
   for x in mv:
    q=0 if abs(R[x[1]]-R[x[0]])==2 else n+1
    v=0 if q>=40 else-neg(ap(b,x),1-s,d-1,-10**9,10**9,1,q)
    if v>ns:ns=v;nb=x
   best=nb
  except X:break
 return ''.join(N[i]for i in best)
def post(p,y):
 r=u.Request(U+p,data=json.dumps(y).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(r)as z:return json.load(z)
 except Exception as e:sys.exit(f"{p}: {e}")
def main():
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  TT.clear()
  while g["status"]=="your_move":
   g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
  print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
 print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
if __name__=="__main__":main()
