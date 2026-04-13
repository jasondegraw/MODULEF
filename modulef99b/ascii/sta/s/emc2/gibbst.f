      subroutine gibbst (n,p,nv,nn,ptvois,vois,m,r,new,option,pfnew,
     +                  impre,nfout)
      integer n,p,nv(0:n+n),nn(0:n),ptvois(n+1),vois(*),m(n),r(n)
     +       ,new,option,pfnew,bnew,impre,nfout
      integer i,j,k,knew,i1,i2,s,debut,fin,step,nbsc,plus
c
c     construction de la stucture de niveau dans nv a partir de nn
c     ------------------------------------------------------------
      nv(0)=n
      do 150 i=1,p+1
       nv(i)=0
150   continue
      do 160 i=1,n
       if(nn(i).ge.0) nv(nn(i)+1)=nv(nn(i)+1)+1
160   continue
      do 170 i=0,p
       nv(i+1) = nv(i+1) + nv(i)
170   continue
      do 180 i=1,n
       if(nn(i).ge.0) then
         j = nn(i)
         nv(j)=nv(j)+1
         nv(nv(j))=i
       endif
180   continue
      do 190 i=p,0,-1
       nv(i+1)=nv(i)
190   continue
      nv(0)=n
      nbsc = nv(p+1)-nv(0)
c     --- fin de la construction ------------------------------------
      if(option.eq.-2) call gibbsi('nv optim=',n,nv,p,impre-1,nfout)
      do 10 i=1,n
       m(i)=3*n+ptvois(i+1)-ptvois(i)
10    continue
      if(abs(option).eq.1) then
        debut = 0
        fin = p
        step = 1
      else
        debut = p
        fin = 0
        step = -1
      endif
      do 40 i=debut,fin,step
       i1 = nv(i)+1
       i2 = nv(i+1)
       call gibbs2(i2-i1+1,nv(i1),m)
       do 30 j=i1,i2
         s =nv(j)
         do 20 k = ptvois(s),ptvois(s+1)-1
          m(vois(k))=min(m(vois(k)),j)
20       continue
30     continue
40    continue
      if(option.gt.0) then
       knew = new
       plus = 1
      else
       knew = new + nbsc + 1
       plus = -1
      endif
      new = new + nbsc
c      if(option.gt.0) then
c        do 60 k = debut , fin , step
c          do 60 j = nv(k+1),nv(k)+1,-1
c            knew = knew + plus
c            r(nv(j)) = knew
c60      continue
c      else
        do 70 k = debut , fin , step
          do 70 j = nv(k)+1,nv(k+1)
            knew = knew + plus
            r(nv(j)) = knew
70      continue
c      endif
      pfnew = 0
      bnew  = 0
      do 110 i=1,n
       k = r(i)
       if(k.gt.0) then
         do 100 j=ptvois(i),ptvois(i+1)-1
          if(r(vois(j)).gt.0) k= min( k , r(vois(j)) )
100      continue
         pfnew = pfnew + r(i)-k+1
         bnew  = max(bnew,r(i)-k+1)
       endif
110   continue
      if(impre.lt.0.or.impre.gt.2) then
        write(nfout,*) '      option =',option,', profile =',pfnew
     +       ,', 1/2 bande =',bnew,', new=',new,', nbs composante=',nbsc
      endif
      end
