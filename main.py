import json as j,os,urllib.request as r
U=os.environ["MAKEFUN_ENV_URL"]
def P(p,b):
 q=r.Request(U+p,data=j.dumps(b).encode())
 try:
  with r.urlopen(q) as x:return j.load(x)
 except Exception as e:return{"e":getattr(e,"code",0)}
NM=[chr(97+((i%4)*2+i//4%2))+str(i//4+1)for i in range(32)]
S=[-1]*128;J=[-1]*128
for s in range(32):
 k=s//4;f=(s%4)*2+k%2
 for d,(a,b) in enumerate(((-1,1),(1,1),(-1,-1),(1,-1))):
  x=f+a;y=k+b
  if 0<=x<8 and 0<=y<8:
   S[s*4+d]=y*4+x//2
   u=x+a;v=y+b
   if 0<=u<8 and 0<=v<8:J[s*4+d]=v*4+u//2
PM=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
PK=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6]
MV=100;KV=130;MA=100000
TT={};HI={};KL={}
NN=[0];LM=12000
class A(Exception):pass
def jp(pa,sq,kg,sd,oc,te,tk,out):
 a=0
 for d in range(0 if kg or sd==0 else 2,4 if kg or sd==1 else 2):
  ld=J[sq*4+d]
  if ld>=0 and not oc>>ld&1 and te>>S[sq*4+d]&1:
   a=1;m=S[sq*4+d];t=tk|1<<m
   if not kg and(sd==0 and ld>27 or sd==1 and ld<4):out.append((pa+(ld,),t,1))
   else:jp(pa+(ld,),ld,kg,sd,oc&~(1<<m),te&~(1<<m),t,out)
 if not a and tk:out.append((pa,tk,0))
def gen(B,W,K,sd):
 us=B if sd==0 else W
 te=W if sd==0 else B
 oc=B|W
 cp=[]
 m=us
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b
  jp((s,),s,1 if K>>s&1 else 0,sd,oc&~(1<<s),te,0,cp)
 if cp:return cp,1
 mv=[]
 m=us
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b
  kg=1 if K>>s&1 else 0
  for d in range(0 if kg or sd==0 else 2,4 if kg or sd==1 else 2):
   t=S[s*4+d]
   if t>=0 and not oc>>t&1:
    mv.append(((s,t),0,1 if not kg and(sd==0 and t>27 or sd==1 and t<4)else 0))
 return mv,0
def ap(B,W,K,sd,m):
 p,t,c=m;f=p[0];g=p[-1]
 if sd==0:
  B=(B&~(1<<f))|(1<<g);W=W&~t
 else:
  W=(W&~(1<<f))|(1<<g);B=B&~t
 K=K&~t
 if K>>f&1:K=(K&~(1<<f))|(1<<g)
 elif c:K|=1<<g
 return B,W,K
def ev(B,W,K,sd):
 mt=0;ps=0
 for m,g in((B,1),(W,-1)):
  while m:
   b=m&-m;i=b.bit_length()-1;m^=b
   if K>>i&1:mt+=g*KV;ps+=g*PK[i]
   else:mt+=g*MV;ps+=g*PM[i if g>0 else 31-i]
 pc=(B|W).bit_count()
 s=mt+ps+mt*(24-pc)//96
 return s if sd==0 else -s
def sr(B,W,K,sd,q,d,a,b,pl):
 NN[0]+=1
 if NN[0]>=LM:raise A
 if q>=40:return 0
 mv,cp=gen(B,W,K,sd)
 if not mv:return -MA+pl
 if d<=0 and not cp:return ev(B,W,K,sd)
 key=(B,W,K,sd,q)
 e=TT.get(key)
 bm=None
 if e and e[0]>=d:
  s=e[1]+pl if abs(e[1])>MA-1000 else e[1]
  if e[2]==0 or e[2]==1 and s>=b or e[2]==2 and s<=a:return s
  if e[2]==1 and s>a:a=s
  if e[2]==2 and s<b:b=s
  bm=e[3]
 k0,k1=KL.get(pl,(None,None))
 def kk(m):
  p,t,c=m
  if m==bm:return 1<<30
  if t:return 10000+100*t.bit_count()+50*(t&K).bit_count()+500*c
  if c:return 5000
  if m==k0:return 4000
  if m==k1:return 3000
  return HI.get((sd,p[0],p[-1]),0)
 mv.sort(key=kk,reverse=True)
 a0=a;best=-MA-1;fl=2
 for m in mv:
  B2,W2,K2=ap(B,W,K,sd,m)
  s=-sr(B2,W2,K2,1-sd,q+(0 if m[1] else 1),d-1,-b,-a,pl+1)
  if s>best:best=s;bm=m
  if s>a:a=s
  if a>=b:fl=1;break
 if fl==2 and best>a0:fl=0
 if len(TT)<300000:
  TT[key]=(d,best-pl if abs(best)>MA-1000 else best,fl,bm)
 if fl==1 and bm is not None and not bm[1] and not bm[2]:
  if k0!=bm:KL[pl]=(bm,k0)
  HI[(sd,bm[0][0],bm[0][-1])]=HI.get((sd,bm[0][0],bm[0][-1]),0)+d*d+1
 return best
def rt(B,W,K,sd,q):
 mv,cp=gen(B,W,K,sd)
 if len(mv)==1:return mv[0]
 KL.clear()
 mv.sort(key=lambda m:m[1].bit_count(),reverse=True)
 best=mv[0];d=1;NN[0]=0
 while d<40:
  try:
   a=-MA-1
   for m in mv:
    B2,W2,K2=ap(B,W,K,sd,m)
    s=-sr(B2,W2,K2,1-sd,q+(0 if m[1] else 1),d-1,-MA-1,-a,1)
    if s>a:a=s;best=m
   mv.remove(best);mv.insert(0,best)
   d+=1
  except A:break
 return best
def parse(p):
 s=p.split();B=W=K=0
 for i,c in enumerate(s[0]):
  v=1<<i
  if c=='b':B|=v
  elif c=='B':B|=v;K|=v
  elif c=='w':W|=v
  elif c=='W':W|=v;K|=v
 return B,W,K,s[1]=='w',int(s[2])
def main():
 while True:
  g=P("/game",{})
  if g.get("status")=="done":return
  if "e" in g:return
  TT.clear();HI.clear()
  while g.get("status")=="your_move":
   B,W,K,sd,q=parse(g["position"])
   mv=rt(B,W,K,sd,q)
   g=P("/move",{"game":g["game"],"move":"".join(NM[x] for x in mv[0])})
   if "e" in g:return
main()
