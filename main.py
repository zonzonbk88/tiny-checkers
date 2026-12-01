import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
P=urllib.request.urlopen
F="abcdefgh"
S=[];J=[]
MP=b"AJFJBBBACGGDFIIEHLLIMPPLQRRRBBBA"
KP=b"AGJDGMJDGMPJMSPJJPSMJPMGDJMGDJGA"
for q in range(32):
 r=q//4;f=q%4*2+r%2
 for a,b in((1,-1),(1,1),(-1,-1),(-1,1)):
  x,y=r+a,f+b;S.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
  x,y=r+2*a,f+2*b;J.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
M=10**5;BUD=10000;CR=(7,0);DM=(range(2),range(2,4))
TT={};KH=[None]*256;HI=[0]*2048;N=[0,BUD]
A=Exception
def ev(b,w,k,sd):
 a=0;p=0;m=b
 while m:
  x=m&-m;m^=x;s=x.bit_length()-1
  if k&x:a+=130;p+=KP[s]-71
  else:a+=100;p+=MP[s]-66
 m=w
 while m:
  x=m&-m;m^=x;s=x.bit_length()-1
  if k&x:a-=130;p-=KP[31-s]-71
  else:a-=100;p-=MP[31-s]-66
 s=a+p+a*(24-b.bit_count()-w.bit_count())//96
 return s if sd==0 else -s
def jmp(sq,cur,kg,dr,oc,th,pa,cp,out,sd):
 an=False
 for d in dr:
  l=J[cur*4+d]
  if l<0 or oc>>l&1:continue
  m=S[cur*4+d]
  if not th>>m&1:continue
  an=True;c=cp|1<<m;np=pa*33+l+1
  if not kg and l//4==CR[sd]:out.append((sq,l,c,np))
  else:jmp(sq,l,kg,dr,oc&~(1<<m),th&~(1<<m),np,c,out,sd)
 if not an and cp:out.append((sq,cur,cp,pa))
def gen(b,w,k,sd,md=0):
 u=b if sd==0 else w;t=w if sd==0 else b;o=b|w;jp=[];st=[];m=u
 while m:
  x=m&-m;m^=x;s=x.bit_length()-1;kg=bool(k&x)
  d=range(4) if kg else DM[sd]
  if md!=2:jmp(s,s,kg,d,o&~x,t,s+1,0,jp,sd)
  if md!=1:
   for z in d:
    l=S[s*4+z]
    if l>=0 and not o>>l&1:st.append((s,l,0,(s+1)*33+l+1))
 return jp if jp else st
def do(b,w,k,sd,m):
 x=1<<m[0]
 nk=k&~m[2]&~x
 if k&x or m[1]//4==CR[sd]:nk|=1<<m[1]
 if sd==0:return (b&~x)|(1<<m[1]),w&~m[2],nk
 return b&~m[2],(w&~x)|(1<<m[1]),nk
def srch(b,w,k,sd,de,al,be,pl,q):
 N[0]+=1
 if N[0]>N[1]:raise A
 if q>=40:return 0
 if de<=0:
  mv=gen(b,w,k,sd,1)
  if not mv:
   mv=gen(b,w,k,sd,2)
   if not mv:return -M+pl
   return ev(b,w,k,sd)
 else:
  mv=gen(b,w,k,sd)
  if not mv:return -M+pl
 if de<0:de=0
 key=(b,w,k,sd,q);e=TT.get(key);tm=None
 if e and e[0]>=de:
  s=e[1]
  if e[2]==0:return s
  if e[2]==1 and s>=be:return s
  if e[2]==2 and s<=al:return s
  tm=e[3]
 ms=[]
 for m in mv:
  if m==tm:sc=10**6
  elif m[2]:
   sc=500000;c=m[2]
   while c:
    x=c&-c;c^=x;sc+=130 if k>>x.bit_length()-1&1 else 100
  elif not k>>m[0]&1 and m[1]//4==CR[sd]:sc=400000
  elif m==KH[pl*2] or m==KH[pl*2+1]:sc=300000
  else:sc=min(HI[sd*1024+m[0]*32+m[1]],6400)//64
  ms.append((-sc,m))
 ms.sort()
 best=-M-1;bm=mv[0];a0=al
 for _,m in ms:
  nb,nw,nk=do(b,w,k,sd,m)
  sc=-srch(nb,nw,nk,1-sd,de-1,-be,-al,pl+1,0 if m[2] else q+1)
  if sc>best:best=sc;bm=m
  if sc>al:al=sc
  if al>=be:
   if not m[2]:
    if m!=KH[pl*2]:KH[pl*2+1]=KH[pl*2];KH[pl*2]=m
    HI[sd*1024+m[0]*32+m[1]]+=de*de+1
   break
 fg=2 if best<=a0 else 1 if best>=be else 0
 TT[key]=(de,best,fg,bm)
 return best
def root(b,w,k,sd,q,mv):
 TT.clear();HI[:]=[0]*2048
 if len(mv)==1:return mv[0]
 order=list(mv);best=mv[0]
 for d in range(1,25):
  N[0]=0;N[1]=BUD
  try:
   sc=[];al=-M-1
   for m in order:
    nb,nw,nk=do(b,w,k,sd,m)
    v=-srch(nb,nw,nk,1-sd,d-1,-M-1,-al,1,0 if m[2] else q+1)
    sc.append((-v,m))
    if v>al:al=v
   sc.sort();best=sc[0][1];order=[m for _,m in sc]
   if -sc[0][0]>=M-100:break
  except A:break
 return best
def post(p,body):
 try:
  with P(U+p,json.dumps(body).encode()) as x:return json.load(x)
 except Exception:return {"_e":1}
def parse(pos):
 t=pos.split();b=w=k=0
 for i,ch in enumerate(t[0]):
  if ch!='.':
   m=1<<i
   if ch in 'bB':b|=m
   else:w|=m
   if ch.isupper():k|=m
 return b,w,k,0 if t[1]=='b' else 1,int(t[2])
while True:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  b,w,k,sd,q=parse(g["position"]);legal=g["legal_moves"]
  mv=gen(b,w,k,sd)
  ch=root(b,w,k,sd,q,mv)
  p=ch[3];s=""
  while p:
   q=p%33-1;p//=33;s=F[q%4*2+q//4%2]+str(q//4+1)+s
  if s not in legal:s=legal[0]
  g=post("/move",{"game":g["game"],"move":s})
  if g.get("_e"):g=post("/move",{"game":g["game"],"move":legal[0]})
