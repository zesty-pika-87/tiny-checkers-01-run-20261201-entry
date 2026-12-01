import json as J,os,sys,urllib.request as U
E=os.environ.get('MAKEFUN_ENV_URL')or sys.exit('no env')
def P(a,b):
 q=U.Request(E+a,data=J.dumps(b).encode(),headers={'content-type':'application/json'})
 try:
  with U.urlopen(q)as r:return J.load(r)
 except Exception as e:sys.exit(str(e))
M=(1<<64)-1;FA=0x101010101010101;FH=0x8080808080808080
S=[i//4*8+2*(i%4)+(i//4&1)for i in range(32)]
C=(0,2,4,5,5,4,2,0)
PM=tuple(r*7+C[f]for r in range(8)for f in range(8))
PK=tuple((3-abs(r-3))*2+C[f]for r in range(8)for f in range(8))
D={0:[(7,FA),(9,FH)],1:[(-7,FH),(-9,FA)]}
DA=[(7,FA),(9,FH),(-7,FH),(-9,FA)]
N=[0];TT={};BUD=10000
class T(Exception):pass
def nm(s):return chr(97+s%8)+str(s//8+1)
def pr(p):
 b=[0,0,0,0]
 for i,c in enumerate(p.split()[0]):
  if c!='.':b['bBwW'.index(c)]|=1<<S[i]
 return b
def jp(A,w,s,p,c,o):
 e=A[2-w*2]|A[3-w*2];oc=A[0]|A[1]|A[2]|A[3];K=(A[w*2+1]>>s)&1
 ds=DA if K else D[w];f=0
 for d,ms in ds:
  v=s+d;l=s+2*d
  if 0<=v<64 and 0<=l<64 and not((1<<s)&ms) and not((1<<v)&ms) and (e>>v)&1 and not((oc>>l)&1):
   f=1;B=A[:];pi=w*2+1 if K else w*2;B[pi]&=~(1<<s);B[2-w*2]&=~(1<<v);B[3-w*2]&=~(1<<v)
   cr=not K and (l//8==7 if w==0 else l//8==0)
   ni=w*2+1 if K or cr else w*2;B[ni]|=1<<l
   if cr:o.append((p+[l],c|(1<<v),1))
   else:jp(B,w,l,p+[l],c|(1<<v),o)
 if not f and len(p)>1:o.append((p,c,0))
def cp(A,w):
 o=[]
 for pi in (w*2,w*2+1):
  b=A[pi]
  while b:
   s=(b&-b).bit_length()-1;b&=b-1;jp(A,w,s,[s],0,o)
 return o
def st(A,w):
 oc=A[0]|A[1]|A[2]|A[3];E=(~oc)&M;o=[]
 for pi in (w*2,w*2+1):
  b=A[pi];ds=DA if pi==w*2+1 else D[w]
  while b:
   s=(b&-b).bit_length()-1;b&=b-1
   for d,ms in ds:
    t=s+d
    if 0<=t<64 and not((1<<s)&ms) and (E>>t)&1:o.append(([s,t],0,1 if pi==w*2 and (t//8==7 if w==0 else t//8==0) else 0))
 return o
def gn(A,w):
 o=cp(A,w)
 return o if o else st(A,w)
def mo(A,w):
 oc=A[0]|A[1]|A[2]|A[3];E=(~oc)&M;m=A[w*2];k=A[w*2+1]
 if w==0:d=(m&~FA)<<7|(m&~FH)<<9|(k&~FA)<<7|(k&~FH)<<9|(k&~FH)>>7|(k&~FA)>>9
 else:d=(m&~FH)>>7|(m&~FA)>>9|(k&~FA)<<7|(k&~FH)<<9|(k&~FH)>>7|(k&~FA)>>9
 return (d&E).bit_count()
def ev(A,w):
 sc=(A[0].bit_count()-A[2].bit_count())*100+(A[1].bit_count()-A[3].bit_count())*160
 for pi in range(4):
  b=A[pi]
  while b:
   s=(b&-b).bit_length()-1;b&=b-1
   if pi==0:sc+=PM[s]
   elif pi==2:sc-=PM[s^56]
   elif pi==1:sc+=PK[s]
   else:sc-=PK[s^56]
 sc+=(A[0]&0x55).bit_count()*4-(A[2]&0xaa00000000000000).bit_count()*4
 sc+=(mo(A,0)-mo(A,1))*2
 return sc if w==0 else -sc
def ap(A,w,mv):
 p,c,cr=mv;B=A[:];pi=w*2+1 if (A[w*2+1]>>p[0])&1 else w*2
 B[pi]&=~(1<<p[0]);B[2-w*2]&=~c;B[3-w*2]&=~c
 B[w*2+1 if pi==w*2+1 or cr else w*2]|=1<<p[-1]
 return B
def qs(A,w,a,b):
 N[0]+=1
 if N[0]>BUD:raise T()
 v=ev(A,w)
 if v>=b:return b
 if v>a:a=v
 for mv in cp(A,w):
  v=-qs(ap(A,w,mv),1-w,-b,-a)
  if v>=b:return b
  if v>a:a=v
 return a
def sr(A,w,d,a,b):
 N[0]+=1
 if N[0]>BUD:raise T()
 if d==0:return qs(A,w,a,b)
 k=(A[0],A[1],A[2],A[3],w);t=TT.get(k);a0=a
 if t and t[0]>=d:
  if t[2]==0:return t[1]
  if t[2]==1:a=max(a,t[1])
  else:b=min(b,t[1])
  if a>=b:return t[1]
 ms=gn(A,w)
 if not ms:return-99999-d
 bm=None;bv=-10**9
 if t:
  for m in ms:
   if m[0][0]==t[3][0] and m[0][-1]==t[3][-1]:bm=m;break
 ms.sort(key=lambda m:(m is not bm,-m[1].bit_count()))
 for m in ms:
  v=-sr(ap(A,w,m),1-w,d-1,-b,-a)
  if v>bv:bv=v;bm=m
  if bv>a:a=bv
  if a>=b:break
 fl=0 if a0<bv<b else 1 if bv>=b else 2
 if len(TT)>250000:TT.clear()
 TT[k]=(d,bv,fl,bm[0])
 return bv
def ch(A,w):
 ms=gn(A,w)
 if len(ms)==1:return ms[0]
 bm=ms[0];N[0]=0;d=0
 try:
  while 1:
   d+=1;a=-10**9
   ms.sort(key=lambda m:m is not bm)
   for m in ms:
    v=-sr(ap(A,w,m),1-w,d-1,-10**9,-a)
    if v>a:a=v;bm=m
 except T:pass
 return bm
if __name__=='__main__':
 while 1:
  g=P('/game',{})
  if g['status']=='done':break
  while g['status']=='your_move':
   p=g['position'];w=0 if p.split()[1]=='b' else 1
   mv=ch(pr(p),w)
   g=P('/move',{'game':g['game'],'move':''.join(nm(s)for s in mv[0])})
  print('game',g['game'],g.get('outcome'),file=sys.stderr)
