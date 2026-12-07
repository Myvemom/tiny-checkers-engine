import json,os,sys,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
M=9999;N=12000;TT={};ND=0;AB=False;LIM=0
JD={7:0,9:1,-9:2,-7:3}
def _t(s,d,k):
 r=s>>2;f=(s&3)*2+(r&1);r+=k-2*k*(d>1);f+=2*k*(d&1)-k
 return r*4+(f>>1)if 0<=r<8>0<=f<8 else-1
S=[_t(s,d,1)for s in range(32)for d in range(4)]
J=[_t(s,d,2)for s in range(32)for d in range(4)]
PM=bytes(b"6@<@:::8;AA=AEE?DJJFLPPJRTTT8886")
PK=bytes(b"08<48@<48@D<@HD<<DH@<D@84<@84<80")
H=[0]*2048;KI=[[0,0]for _ in range(128)]
def jp(s0,sq,kg,fi,la,oc,th,tk,cr):
 r=[]
 for d in range(fi,la+1):
  l=J[sq*4+d]
  if l<0 or oc>>l&1:continue
  m=S[sq*4+d]
  if not th>>m&1:continue
  t=tk|1<<m
  if not kg and cr>>l&1:r.append(s0|l<<5|1024|t<<11)
  else:r+=jp(s0,l,kg,fi,la,oc&~(1<<m),th&~(1<<m),t,cr)
 if not r and tk:r.append(s0|sq<<5|tk<<11)
 return r
def gen(b,w,k,sd):
 us,th=(b,w)if sd==0 else(w,b);oc=b|w;cr=[15<<28,15][sd];ps=[]
 p=us
 while p:
  l=p&-p;s=l.bit_length()-1;p^=l;kg=k>>s&1;ps.append((s,kg,(0,3)if kg else((0,1)if sd==0 else(2,3))))
 mv=[]
 for s,kg,(fi,la) in ps:mv+=jp(s,s,kg,fi,la,oc&~(1<<s),th,0,cr)
 if mv:return mv
 for s,kg,(fi,la) in ps:
  for d in range(fi,la+1):
   t=S[s*4+d]
   if t>=0 and not oc>>t&1:mv.append(s|t<<5|(1024 if not kg and cr>>t&1 else 0))
 return mv
def ev(b,w,k,sd):
 m=p=0;x=b|w;n=x.bit_count()
 while x:
  l=x&-x;s=l.bit_length()-1;x^=l;g=2*(b>>s&1)-1;t=s if g>0 else 31-s
  if k>>s&1:m+=g*250;p+=g*(PK[t]-56)
  else:m+=g*100;p+=g*(PM[t]-56)
 s=m+p+m*(24-n)//96
 return s*(1,-1)[sd]
def ap(b,w,k,sd,m):
 f=m&31;t=m>>5&31;c=m>>11;u=1<<f;v=1<<t
 b,w=(b^u|v,w&~c)if sd==0 else(b&~c,w^u|v)
 return b,w,k&~c^((u|v)if k>>f&1 else v if m>>10&1 else 0)
def ok(m,k,sd,tm,pl):
 if m==tm:return 6<<30
 c=m>>11
 if c:return(5<<30)+((c.bit_count()*4+(c&k).bit_count())*2+(1 if m>>10&1 else 0))
 if m>>10&1:return 4<<30
 if m==KI[pl][0]or m==KI[pl][1]:return 3<<30
 return H[sd*1024+(m&1023)]
def sr(b,w,k,sd,q,d,a,be,pl,gp):
 global ND,AB
 ND+=1
 if LIM and ND>=LIM:AB=True;return 0
 if q>=40 or gp+pl>=400:return 0
 ms=gen(b,w,k,sd)
 if not ms:return -M+pl
 if pl>=128 or(d<=0 and not ms[0]>>11):return ev(b,w,k,sd)
 if d<0:d=0
 key=(b,w,k,sd,q);e=TT.get(key);tm=-1
 if e and e[0]>=d:
  s=e[1]-(pl if e[1]>M-128 else-pl if e[1]<-M+128 else 0)
  if e[2]<2 or(e[2]==2 and s>=be)or(e[2]==3 and s<=a):return s
  tm=e[3]
 ms.sort(key=lambda m:-ok(m,k,sd,tm,pl))
 a0=a;best=-M-1;bm=ms[0]
 for m in ms:
  nb,nw,nk=ap(b,w,k,sd,m)
  s=-sr(nb,nw,nk,sd^1,0 if m>>11 else q+1,d-1,-be,-a,pl+1,gp)
  if AB:return 0
  if s>best:best=s;bm=m
  if s>a:a=s
  if a>=be:
   if m<1024:
    if KI[pl][0]!=m:KI[pl][1]=KI[pl][0];KI[pl][0]=m
    H[sd*1024+(m&1023)]+=d*d+1
   break
 fl=3 if best<=a0 else 2 if best>=be else 1
 st=best+(pl if best>M-128 else-pl if best<-M+128 else 0)
 if len(TT)>300000:TT.clear()
 TT[key]=(d,st,fl,bm)
 return best
def root(b,w,k,sd,q,gp,lg):
 global ND,AB,LIM
 if len(lg)==1:return lg[0][1]
 ND=0;AB=False;best=lg[0]
 for d in range(1,65):
  LIM=0 if d==1 else N
  a=-M-1
  for mv in lg:
   nb,nw,nk=ap(b,w,k,sd,mv[0])
   mv[2]=-sr(nb,nw,nk,sd^1,0 if mv[0]>>11 else q+1,d-1,-M-1,-a,1,gp)
   if AB:break
   if mv[2]>a:a=mv[2]
  if AB:break
  lg.sort(key=lambda x:-x[2]);best=lg[0]
  if best[2]>=M-128:break
 return best[1]
def post(p,y):
 r=u.Request(E+p,json.dumps(y).encode())
 try:
  with u.urlopen(r)as x:return json.load(x)
 except u.HTTPError as e:
  return None if e.code==400 else exit(e.code)
def pm(k,sd,mv):
 sqs=[int(b)*4-4+(ord(a)-97)//2 for a,b in zip(mv[::2],mv[1::2])];f=sqs[0];t=sqs[-1];c=0
 for a,b2 in zip(sqs,sqs[1:]):
  if abs(a-b2)>6:c|=1<<S[a*4+JD[b2-a]]
 cr=1024*(not k>>f&1 and(t>=28 if sd==0 else t<4))
 return[f|t<<5|cr|c<<11,mv,0]
while(g:=post("/game",{}))["status"]!="done":
 while g["status"]=="your_move":
  f=g["position"].split();b=w=k=0
  for i,ch in enumerate(f[0]):
   q=1<<i;b|=q*(ch in'bB');w|=q*(ch in'wW');k|=q*(ch in'BW')
  sd=f[1]!='b';q=int(f[2])
  lg=[pm(k,sd,m)for m in g["legal_moves"]]
  mv=root(b,w,k,sd,q,g["plies"],lg)
  r=post("/move",{"game":g["game"],"move":mv})
  if r is None:r=post("/move",{"game":g["game"],"move":lg[0][1]})
  g=r
