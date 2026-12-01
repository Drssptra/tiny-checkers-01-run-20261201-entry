import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
S=[-1]*128;J=[-1]*128
for i in range(32):
 r=i>>2;f=(i&3)*2+(r&1)
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:S[i*4+d]=x*4+(y-(x&1))//2
  x,y=r+2*a,f+2*b
  if 0<=x<8 and 0<=y<8:J[i*4+d]=x*4+(y-(x&1))//2
PM=[0]*32;PK=[0]*32
for i in range(32):
 r=i>>2;f=(i&3)*2+(r&1)
 PM[i]=4*r+(2 if 1<f<6 else 0)+(5 if r==0 else 0)
 PK[i]=max(0,6-abs(r-3)-abs(f-3))
N=[0];TT={};KL={};BUD=20000
class AB(Exception):pass
def sq(n):r=ord(n[1])-49;f=ord(n[0])-97;return r*4+(f-(r&1))//2
def nm(i):return F[(i&3)*2+((i>>2)&1)]+str((i>>2)+1)
def caps(b,s,i,path,taken,sc):
 o=[];p=b[i];k=abs(p)==2
 for d in (range(4) if k else (0,1) if s>0 else (2,3)):
  m=S[i*4+d];l=J[i*4+d]
  if m>=0 and l>=0 and b[l]==0 and b[m]*s<0:
   n=b[:];n[m]=0;n[l]=n[i];n[i]=0;v=sc+(3 if abs(b[m])==2 else 1)
   if not k and ((s>0 and l>=28) or (s<0 and l<4)):
    n[l]=2*s;o.append((path+[l],taken+(m,),v+10))
   else:o+=caps(n,s,l,path+[l],taken+(m,),v)
 if not o and taken:o=[(path,taken,sc)]
 return o
def gen(b,s):
 c=[];q=[]
 for i,p in enumerate(b):
  if p*s>0:
   f=0
   for d in (range(4) if abs(p)==2 else (0,1) if s>0 else (2,3)):
    m=S[i*4+d];l=J[i*4+d]
    if m>=0 and l>=0 and b[l]==0 and b[m]*s<0:f=1;break
    if m>=0 and b[m]==0:q.append(([i,m],(),5 if (s>0 and m>=28) or (s<0 and m<4) else 0))
   if f:c+=caps(b,s,i,[i],(),0)
 if c:return c
 return q
def apply(b,mv,s):
 p=mv[0];t=mv[1];n=b[:];v=n[p[0]];n[p[0]]=0
 for x in t:n[x]=0
 n[p[-1]]=2*s if abs(v)==1 and ((s>0 and p[-1]>=28) or (s<0 and p[-1]<4)) else v
 return n
def ev(b,s):
 t=0
 for i,p in enumerate(b):
  if p==1:t+=100+PM[i]
  elif p==2:t+=160+PK[i]
  elif p==-1:t-=100+PM[31-i]
  elif p==-2:t-=160+PK[31-i]
 return t*s
def srch(b,s,d,a,be,nc,ply):
 N[0]+=1
 if N[0]>BUD:raise AB
 if nc>=40 or ply>=400:return 0
 t=tuple(b);k=(t,s,nc);e=TT.get(k);bm=None
 if e is not None:
  v,f,dd,bm=e
  if dd>=d and (f==0 or (f==1 and v>=be) or (f==2 and v<=a)):return v
 ms=gen(b,s)
 if not ms:return -99999+ply
 if d<=0 and not ms[0][1]:return ev(b,s)
 ms.sort(key=lambda m:-m[2]-(8 if m[0] in KL.get(ply,()) else 0)) if len(ms)>1 else ms
 if bm:
  for x in range(len(ms)):
   if ms[x][0]==bm:ms.insert(0,ms.pop(x));break
 v=-999999;a0=a;bb=None
 for m in ms:
  c=apply(b,m,s);w=-srch(c,-s,d-1,-be,-a,nc+1 if not m[1] else 0,ply+1)
  if w>v:v=w;bb=m[0]
  if v>a:a=v
  if a>=be:
   if not m[1]:KL[ply]=[m[0]]+KL.get(ply,[])[:1]
   break
 TT[k]=(v,0 if a0<v<be else 1 if v>=be else 2,d,bb)
 return v
def best(b,s,legal,ply,nc):
 if len(legal)==1:return legal[0]
 global BUD
 pc=sum(1 for p in b if p)
 BUD=12000 if pc>12 else 20000 if pc>8 else 30000
 if len(TT)>400000:TT.clear();KL.clear()
 ms=[]
 for mv in legal:
  p=[sq(mv[i:i+2]) for i in range(0,len(mv),2)];t=[]
  for x,y in zip(p,p[1:]):
   if abs((x>>2)-(y>>2))==2:
    r=((x>>2)+(y>>2))//2;f=(((x&3)*2+((x>>2)&1))+((y&3)*2+((y>>2)&1)))//2;t.append(r*4+(f-(r&1))//2)
  ms.append((p,tuple(t)))
 out=legal[0];N[0]=0
 for d in (2,4,6,8,10,12,14):
  try:
   a=-999999;bb=out
   for mv,mm in zip(legal,ms):
    c=apply(b,mm,s);w=-srch(c,-s,d-1,-999999,999999,nc+1 if not mm[1] else 0,ply+1)
    if w>a:a=w;bb=mv
   out=bb
  except AB:break
 return out
def post(p,body):
 q=u.Request(E+p,data=json.dumps(body).encode(),headers={"Content-Type":"application/json"})
 with u.urlopen(q) as r:return json.load(r)
def main():
 while True:
  g=post("/game",{})
  if g.get("status")=="done":break
  while g.get("status")=="your_move":
   f=g["position"].split()
   b=[{".":0,"b":1,"B":2,"w":-1,"W":-2}[c] for c in f[0]]
   s=1 if f[1]=="b" else -1
   mv=best(b,s,g["legal_moves"],g["plies"],int(f[2]))
   g=post("/move",{"game":g["game"],"move":mv})
  print("game",g["game"],g.get("outcome"),g.get("reason"),file=sys.stderr)
 print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
if __name__=="__main__":main()
