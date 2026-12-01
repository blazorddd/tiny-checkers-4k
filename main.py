import json as j,os,urllib.request as u,random
U=os.getenv("MAKEFUN_ENV_URL","http://127.0.0.1:8080")
R=[q>>2 for q in range(32)]
F=[(q&3)*2+(q>>2&1) for q in range(32)]
D=[(-1,-1),(-1,1),(1,-1),(1,1)]
random.seed(7)
Z=[random.getrandbits(64) for _ in range(129)]
A=[6,0,3,6,10,15,22,0]
MA=10**5
NODES=6000
TT=[0]*(1<<17)
KL=[0]*64
cn=ab=GP=0
def dc(c,o,p,s,k,ds,oo,M,C,pr):
 f=0
 for a,b in ds:
  r=R[c]+a;g=F[c]+b
  if r&~7 or g&~7:continue
  m=r*4+(g>>1)
  if not(o>>m)&1:continue
  r+=a;g+=b
  if r&~7 or g&~7:continue
  l=r*4+(g>>1)
  if (oo>>l)&1 or (o>>l)&1:continue
  f=1;q=p|(1<<m)
  if not k and R[l]==pr:M.append(s|(l<<5)|1024);C.append(q)
  else:dc(l,o^(1<<m),q,s,k,ds,oo,M,C,pr)
 if not f and p:M.append(s|(c<<5));C.append(p)
def gn(B,W,K,sd):
 O=B if not sd else W;E=W if not sd else B;oc=B|W;M=[];C=[];o=O;pr=7*(not sd)
 while o:
  b=o&-o;s=b.bit_length()-1;o^=b;k=(K>>s)&1
  dc(s,E,0,s,k,D if k else D[2:] if not sd else D[:2],O^b,M,C,pr)
 if M:return M,C
 o=O
 while o:
  b=o&-o;s=b.bit_length()-1;o^=b;k=(K>>s)&1
  for a,b in D if k else D[2:] if not sd else D[:2]:
   r=R[s]+a;g=F[s]+b
   if 0<=r<8 and 0<=g<8:
    t=r*4+(g>>1)
    if not(oc>>t)&1:M.append(s|(t<<5)|(1024 if not k and R[t]==pr else 0));C.append(0)
 return M,C
def ev(B,W,K,sd,n):
 s=0;p=0;x=B|W
 while x:
  q=(x&-x).bit_length()-1;x&=x-1;p+=1;k=(B>>q)&1
  v=154+3*(min(F[q],7-F[q])+min(R[q],7-R[q])) if (K>>q)&1 else 100+A[R[q] if k else 7-R[q]]
  s+=v if k else -v
 s+=s*(24-p)//96
 return s*(1-2*sd)+2*(n-len(gn(B,W,K,1-sd)[0]))
def ap(B,W,K,sd,m,c,h):
 f=m&31;t=(m>>5)&31;y=m>>10;k=(K>>f)&1;o=sd*2
 h^=Z[f*4+o+k]^Z[t*4+o+(k or y)]
 x=c
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b
  h^=Z[q*4+2-o+((K>>q)&1)]
 if sd:W^=(1<<f)|(1<<t);B&=~c
 else:B^=(1<<f)|(1<<t);W&=~c
 K&=~((1<<f)|c)
 if k or y:K|=1<<t
 h^=Z[128]
 return B,W,K,h
def ps(s):
 p=s.split();B=W=K=h=0
 for i,ch in enumerate(p[0]):
  if ch!='.':
   t="bBwW".index(ch);b=1<<i;h^=Z[i*4+t]
   if t<2:B|=b
   else:W|=b
   if t&1:K|=b
 sd=p[1]!='b'
 if sd:h^=Z[128]
 return B,W,K,sd,int(p[2]),h
def ng(B,W,K,sd,q,pl,d,a,b,h):
 global cn,ab;cn+=1
 if cn>NODES:ab=1;return 0
 if q>=40 or GP+pl>=400:return 0
 M,C=gn(B,W,K,sd)
 if not M:return -MA+pl
 i=h&131071;e=TT[i];tm=0;ao=a;bo=b
 if e and e[0]==h:
  tm=e[4]
  if e[2]>=d:
   if e[3]==0:return e[1]
   a=max(a,e[1]) if e[3]==1 else a
   b=min(b,e[1]) if e[3]==2 else b
   if a>=b:return e[1]
 best=-MA
 if d==0:
  s=ev(B,W,K,sd,len(M));best=s
  if s>=b:return b
  if s>a:a=s
  if not C or C[0]==0:return a
 O=sorted(range(len(M)),key=lambda i:-(10000*(M[i]==tm)+5000*(M[i]==KL[pl])+C[i].bit_count()*100+(C[i]&K).bit_count()*60+(100 if M[i]&1024 else 0)))
 bm=0;bc=0
 for j,idx in enumerate(O):
  m=M[idx];c=C[idx]
  B2,W2,K2,h2=ap(B,W,K,sd,m,c,h)
  qq=0 if c else q+1;cd=d-1 if d>0 else 0
  if j==0:s=-ng(B2,W2,K2,1-sd,qq,pl+1,cd,-b,-a,h2)
  else:
   s=-ng(B2,W2,K2,1-sd,qq,pl+1,cd,-a-1,-a,h2)
   if not ab and a<s<b:s=-ng(B2,W2,K2,1-sd,qq,pl+1,cd,-b,-a,h2)
  if ab:return 0
  if s>best:best=s;bm=m;bc=c
  if s>a:a=s
  if a>=b:KL[pl]=m;break
 TT[i]=(h,best,d,2*(best<=ao)+(best>=bo),bm,bc)
 return best
def rt(B,W,K,sd,q,pl,h):
 global cn,ab,GP
 GP=pl;cn=0;ab=0
 M,C=gn(B,W,K,sd)
 if not M:return 0,0
 if len(M)==1:return M[0],C[0]
 bm=M[0];bc=C[0]
 for d in range(1,65):
  if ab:break
  ng(B,W,K,sd,q,0,d,-MA,MA,h)
  if ab:break
  e=TT[h&131071]
  if e and e[0]==h:bm,bc=e[4],e[5]
 return bm,bc
def po(p,b):
 with u.urlopen(u.Request(U+p,j.dumps(b).encode())) as x:return j.load(x)
def main():
 while True:
  g=po("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   B,W,K,sd,q,h=ps(g["position"])
   m,c=rt(B,W,K,sd,q,g["plies"],h)
   mv=None
   for lm in g["legal_moves"]:
    sq=[(int(lm[i+1])-1)*4+(ord(lm[i])-97)//2 for i in range(0,len(lm),2)]
    if sq[0]!=m&31 or sq[-1]!=(m>>5)&31:continue
    cp=0
    for a,b in zip(sq,sq[1:]):
     if abs(R[a]-R[b])==2:cp|=1<<((R[a]+R[b])//2*4+(F[a]+F[b])//4)
    if cp==c:mv=lm;break
   mv=mv or g["legal_moves"][0]
   g=po("/move",{"game":g["game"],"move":mv})
main()
