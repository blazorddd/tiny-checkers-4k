import json,os,sys,urllib.request as u
ND=7000
A=[6,0,3,6,10,15,22,0]
R=[s>>2 for s in range(32)]
F=[(s&3)*2+((s>>2)&1)for s in range(32)]
SD=[[]for _ in range(32)];JM=[[]for _ in range(32)]
for s in range(32):
 r,f=R[s],F[s]
 for d,e in((1,1),(1,-1),(-1,1),(-1,-1)):
  a,b=r+d,f+e
  if 0<=a<8 and 0<=b<8:
   t=a*4+b//2;SD[s].append((t,d));c,g=r+2*d,f+2*e
   if 0<=c<8 and 0<=g<8:JM[s].append((c*4+g//2,t,d))
SZ=1<<17
TK=[0]*SZ;TM=[0]*SZ;TS=[0]*SZ;TD=[0]*SZ;TF=[0]*SZ
KL=[0]*64
N=[0,0,0]
class Ab(Exception):pass
def ps(p):
 t,sd,q=p.split();sd=1 if sd=='w' else 0;B=W=K=0
 for i,ch in enumerate(t):
  if ch!='.':
   b=1<<i
   if ch in 'bB':B|=b
   else:W|=b
   if ch.isupper():K|=b
 return B,W,K,sd
def gn(B,W,K,sd):
 own=B if sd==0 else W;oc=B|W;out=[]
 def jp(cu,bB,bW,bK,cap,fr):
  kg=(bK>>cu)&1;fd=False
  for u,m,dr in JM[cu]:
   if not kg and dr!=1-2*sd:continue
   if((bW if sd==0 else bB)>>m)&1 and not((bB|bW)>>u)&1:
    fd=True;nB=bB;nW=bW
    if sd==0:nW&=~(1<<m)
    else:nB&=~(1<<m)
    if sd==0:nB=(nB&~(1<<cu))|(1<<u)
    else:nW=(nW&~(1<<cu))|(1<<u)
    nK=bK&~(1<<cu)
    if kg:nK|=(1<<u)
    jp(u,nB,nW,nK,cap|(1<<m),fr)
  if not fd and cap:out.append((fr|(cu<<5),cap))
 bb=own
 while bb:
  b=bb&-bb;s=b.bit_length()-1;bb^=b;jp(s,B,W,K,0,s)
 if out:return out
 while own:
  b=own&-own;s=b.bit_length()-1;own^=b;kg=(K>>s)&1
  for t,dr in SD[s]:
   if(kg or dr==1-2*sd)and not(oc>>t)&1:out.append((s|(t<<5),0))
 return out
def mk(B,W,K,m,c,sd):
 f=m&31;t=(m>>5)&31;kg=(K>>f)&1
 if sd==0:B=(B&~(1<<f))|(1<<t);W&=~c
 else:W=(W&~(1<<f))|(1<<t);B&=~c
 K&=~(1<<f)
 if kg or t//4==7-7*sd:K|=(1<<t)
 return B,W,K
def ev(B,W,K,sd,mc):
 d=0;pc=0;bb=B|W
 while bb:
  b=bb&-bb;s=b.bit_length()-1;bb^=b;pc+=1;kg=(K>>s)&1;r=R[s];f=F[s];bl=(B>>s)&1
  v=(160 if kg else 100)+(3*(min(f,7-f)+min(r,7-r))-6 if kg else A[r]if bl else A[7-r])
  d+=v if bl else -v
 d=d if sd==0 else -d
 return d+d*(24-pc)//96+2*(len(mc)-len(gn(B,W,K,1-sd)))
def sr(B,W,K,sd,dp,al,be,pl):
 N[0]+=1
 if N[0]>ND:raise Ab
 mc=gn(B,W,K,sd)
 if not mc:return -10000+pl
 if dp<=0 and not mc[0][1]:return ev(B,W,K,sd,mc)
 i=(B+3*W+5*K+sd)&131071;tt=0;ky=(B,W,K,sd);e=TK[i]
 if e and e[0]==ky and e[3]>=dp:
  tt=e[1];s=e[2];f=e[4]
  if f<1 or(f==1 and s>=be)or(f==2 and s<=al):return s
 a0=al;bs=-10001;bm=0;bc=0
 for j,(m,c) in enumerate(sorted(mc,key=lambda x:1000*(x[0]==tt)+(100+10*x[1].bit_count()+(50 if x[1]&K else 0)if x[1]else(50 if x[0]==KL[pl]else 0)),reverse=True)):
  nB,nW,nK=mk(B,W,K,m,c,sd)
  if j==0:s=-sr(nB,nW,nK,1-sd,dp-1,-be,-al,pl+1)
  else:
   s=-sr(nB,nW,nK,1-sd,dp-1,-al-1,-al,pl+1)
   if al<s<be:s=-sr(nB,nW,nK,1-sd,dp-1,-be,-al,pl+1)
  if s>bs:bs=s;bm=m;bc=c
  if s>al:al=s
  if al>=be:
   if not c:KL[pl]=m
   break
 if pl==0:N[1]=bm;N[2]=bc
 TK[i]=ky;TM[i]=bm;TS[i]=bs;TD[i]=dp;TF[i]=(bs>=be)+2*(bs<=a0)
 return bs
def rt(B,W,K,sd):
 mc=gn(B,W,K,sd)
 if not mc:return 0,0
 if len(mc)==1:return mc[0]
 N[0]=0;N[1],N[2]=mc[0]
 for dp in range(99):
  try:sr(B,W,K,sd,dp,-10001,10001,0)
  except Ab:break
 return N[1],N[2]
def pth(B,W,K,sd,m,c):
 f=m&31;t=(m>>5)&31
 if not c:return [f,t]
 st=[(f,B,W,K,0,[f])]
 while st:
  cu,bB,bW,bK,cap,ph=st.pop()
  if cu==t and cap==c:return ph
  kg=(bK>>cu)&1
  for u,md,dr in JM[cu]:
   if not kg and dr!=1-2*sd:continue
   if((bW if sd==0 else bB)>>md)&1 and not((bB|bW)>>u)&1 and((1<<md)&c):
    nB=bB;nW=bW
    if sd==0:nW&=~(1<<md);nB=(nB&~(1<<cu))|(1<<u)
    else:nB&=~(1<<md);nW=(nW&~(1<<cu))|(1<<u)
    nK=bK&~(1<<cu)
    if kg:nK|=(1<<u)
    st.append((u,nB,nW,nK,cap|(1<<md),ph+[u]))
 return [f,t]
def post(p,b):
 r=u.Request(U+p,data=json.dumps(b).encode(),headers={'content-type':'application/json'})
 try:
  with u.urlopen(r)as x:return json.load(x)
 except Exception:sys.exit(p)
def main():
 global U
 U=os.environ.get('MAKEFUN_ENV_URL')or sys.exit(1)
 while True:
  g=post('/game',{})
  if g['status']=='done':break
  while g['status']=='your_move':
   B,W,K,sd=ps(g['position'])
   bm,bc=rt(B,W,K,sd)
   g=post('/move',{'game':g['game'],'move':''.join(chr(97+F[s])+str(R[s]+1)for s in pth(B,W,K,sd,bm,bc))})
main()
