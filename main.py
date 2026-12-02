import json,os,sys,urllib.request as R
U=os.environ.get("MAKEFUN_ENV_URL");F="abcdefgh"
def post(p,b):
 try:
  with R.urlopen(U+p,json.dumps(b).encode()) as r:return json.load(r)
 except Exception as x:sys.exit(f"{p}:{x}")
X=(1,1,-1,-1);Z=(-1,1,-1,1);S=[]
for a in range(32):
 r=a>>2;f=(a&3)*2+(r&1)
 for d in range(4):
  r1=r+X[d];f1=f+Z[d]
  S.append(r1*4+(f1>>1) if 0<=r1<8 and 0<=f1<8 else -1)
J=[S[S[a*4+d]*4+d] if S[a*4+d]>=0 else -1 for a in range(32) for d in range(4)]
PM=(-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1)
PK=(-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6)
B=W=K=D=Q=0;TT={};ND=[0];AB=[0,0];KL=[[0,0] for _ in range(64)];HS={}
def nm(s):return F[(s&3)*2+((s>>2)&1)]+str((s>>2)+1)
def ev():
 t=p=0;b=B;w=W
 while b:
  x=b&-b;a=x.bit_length()-1;b^=x;k=(K>>a)&1;t+=130 if k else 100;p+=PK[a] if k else PM[a]
 while w:
  x=w&-w;a=x.bit_length()-1;w^=x;k=(K>>a)&1;t-=130 if k else 100;p-=PK[31-a] if k else PM[31-a]
 n=(B|W).bit_count();s=t+p+t*(24-n)//96
 return s if D==0 else -s
def dl(g):return(0,3) if g else((0,1) if D==0 else(2,3))
def jp(s,a,g,f,l,o,t,c,C,O,p):
 y=0
 for d in range(f,l+1):
  n=J[a*4+d]
  if n<0 or(o>>n)&1:continue
  m=S[a*4+d]
  if not(t>>m)&1:continue
  y=1;v=c|(1<<m);q=p+nm(n) if p is not None else None
  if not g and(C>>n)&1:O.append((s|(n<<5)|(1<<10),v,q))
  else:jp(s,n,g,f,l,o&~(1<<m),t&~(1<<m),v,C,O,q)
 if not y and c:O.append((s|(a<<5),c,p))
def gen(pth):
 q=(B,W)[D];h=(W,B)[D];o=B|W;C=0xF0000000 if D==0 else 15;O=[];m=q
 while m:
  x=m&-m;a=x.bit_length()-1;m^=x;g=(K>>a)&1;f,l=dl(g)
  jp(a,a,g,f,l,o^x,h,0,C,O,nm(a) if pth else None)
 if O:return O if pth else[(a,b) for a,b,_ in O]
 m=q
 while m:
  x=m&-m;a=x.bit_length()-1;m^=x;g=(K>>a)&1;f,l=dl(g)
  for d in range(f,l+1):
   t=S[a*4+d]
   if t>=0 and not(o>>t)&1:O.append((a|(t<<5)|((1<<10) if not g and(C>>t)&1 else 0),0,nm(a)+nm(t) if pth else None))
 return O if pth else[(a,b) for a,b,_ in O]
def mk(pk,cp):
 global B,W,K,D,Q
 u=(B,W,K,D,Q);f=pk&31;t=(pk>>5)&31;c=(pk>>10)&1;g=(K>>f)&1
 if D==0:B=(B^(1<<f))|(1<<t);W&=~cp
 else:W=(W^(1<<f))|(1<<t);B&=~cp
 k=K&~cp
 if g:k^=(1<<f)|(1<<t)
 elif c:k|=1<<t
 K=k;Q=0 if cp else Q+1;D^=1
 return u
def um(u):
 global B,W,K,D,Q;B,W,K,D,Q=u
def sr(d,al,be,pl):
 ND[0]+=1
 if AB[1] and ND[0]>=AB[1]:AB[0]=1;return 0
 if Q>=40:return 0
 v=gen(0)
 if not v:return -100000+pl
 cp=v[0][1]!=0
 if pl>=128 or(d<=0 and not cp):return ev()
 z=(B,W,K,D,Q);e=TT.get(z);tm=0
 if e and e[0]>=d:
  s=e[1]
  if e[2]==1 or(e[2]==2 and s>=be)or(e[2]==3 and s<=al):return s
  tm=(e[3],e[4])
 def ok(mc):
  pk,cp=mc
  if tm and mc==tm:return 6000000
  if cp:return 5000000+(100*cp.bit_count()+30*(cp&K).bit_count())*10+(1 if(pk>>10)&1 else 0)
  if(pk>>10)&1:return 4000000
  if KL[pl][0]==mc:return 3000001
  if KL[pl][1]==mc:return 3000000
  return HS.get(mc,0)
 v.sort(key=ok,reverse=True);a0=al;bs=-100001;bm=v[0]
 for mc in v:
  pk,cp=mc;u=mk(pk,cp);sc=-sr(d-1,-be,-al,pl+1);um(u)
  if AB[0]:return 0
  if sc>bs:bs,bm=sc,mc
  if sc>al:al=sc
  if al>=be:
   if cp==0 and not(pk>>10)&1:
    KL[pl][1]=KL[pl][0];KL[pl][0]=mc;HS[mc]=HS.get(mc,0)+d*d+1
   break
 fl=3 if bs<=a0 else 2 if bs>=be else 1
 TT[z]=(d,bs,fl,bm[0],bm[1])
 return bs
def rt():
 HS.clear();KL[:]=[[0,0] for _ in range(64)]
 v=gen(1)
 if len(v)==1:return v[0][2]
 o=[(pk,cp) for pk,cp,pa in v];st={(pk,cp):pa for pk,cp,pa in v};bs=o[0]
 ND[0]=0;AB[1]=20000
 for d in range(1,11):
  AB[0]=0;al=-100001;sc={}
  for mc in o:
   u=mk(*mc);s=-sr(d-1,-100001,-al,1);um(u)
   if AB[0]:break
   sc[mc]=s
   if s>al:al=s
  if AB[0]:break
  o.sort(key=sc.__getitem__,reverse=True);bs=o[0]
  if sc[bs]>=99800:break
 return st[bs]
def bd_of(pos):
 global B,W,K,D,Q
 a=pos.split();B=W=K=0
 for i,ch in enumerate(a[0]):
  v="bBwW".find(ch)
  if v>=0:
   if v<2:B|=1<<i
   else:W|=1<<i
   if v&1:K|=1<<i
 D=0 if a[1]=="b" else 1;Q=int(a[2])
while(g:=post("/game",{}))["status"]!="done":
 while g["status"]=="your_move":bd_of(g["position"]);g=post("/move",{"game":g["game"],"move":rt()})
