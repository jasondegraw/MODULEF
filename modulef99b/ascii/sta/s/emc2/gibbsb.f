      subroutine gibbsb(x,y,n,ptvois,vois,nx,ny,nv,nn,m,wh,wl,r
     +                 ,impre,nfout)
c+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      integer x,y,n,ptvois(1:n+1),vois(*),nv(0:n+n),impre,nfout
      integer nx(n),ny(n),nn(0:n),m(n),r(n),wh(0:n-1),wl(0:n-1)
      integer i,j,k,p,s,lg,l0,h0,niveau,mxcanx,mxcany
     +       ,i1,i2,nbc
      integer unmark,mark,rien
      parameter (unmark=-2**30,mark=unmark+1,rien=unmark+2)
      logical flag
c......................................................................
c     attention on met la descente optimiser dans r <0 ou nulle
c.......................................................................
      call gibbsd(y,n,ptvois,vois,nv,r,niveau)
      call gibbsi ('nv y =',n,nv,niveau,impre,nfout)
      call gibbsc(ny,nv,niveau,n,mxcany)
      call gibbsd(x,n,ptvois,vois,nv,r,niveau)
      call gibbsi ('nv x =',n,nv,niveau,impre,nfout)
      p = niveau
      call gibbsc(nx,nv,niveau,n,mxcanx)
      flag = .false.
      do 20 i=1,n
       if(nx(i)+ny(i).eq.p) then
         r(i) = -nx(i)
       elseif(nx(i).ge.0) then
         flag = .true.
         r(i) = unmark
       else
         if(r(i).le.0) r(i)= rien
       endif
20    continue
      if(flag) then
c       calcul des composantes connexe du graphe sans les sommets de nn
c       ---------------------------------------------------------------
        j = n
        k = 0
        nbc = 0
        nv(nbc)=j
30      continue
        k = k + 1
        if(k.le.n) then
          if(r(k).eq.unmark) then
c           recherche de la fermeture transitive partant de k
            nbc = nbc + 1
            i = -1
            s = k
40          continue
            i  = i + 1
            wl(i) = ptvois(s)
            wh(i) = ptvois(s+1)
            j = j + 1
            nv(j)   = s
            r(s) = mark
50          continue
            if(i.ge.0) then
              if(wl(i).lt.wh(i))then
                s = vois(wl(i))
                wl(i)=wl(i)+1
                if(r(s).eq.unmark) goto 40
                goto 50
              endif
              i = i - 1
              goto 50
            endif
            nv(nbc) = j
            m(nbc) = nbc
          endif
          goto 30
        endif
        if(impre.lt.0) write(nfout,*)
     +         ' nb de composante connexe du graphe reduit =',nbc
c--------------- fin de construction des composantes connexes---------
c        nv(0)=n
        if(impre.le.-10) write(nfout,5555)'nv(0:n+n) = ',(nv(i),i=0,n+n)
        call gibbs1(nbc,m,nv)
        if(impre.le.-10)write(nfout,5555)'trie m =',(m(i),i=1,nbc)
        do 60 i=0,p
         nn(i)=0
60      continue
        do 70 i=1,n
         j = -r(i)
         if(j.ge.0.and.j.le.p)  nn(j)=nn(j)+1
70      continue
c
c       boucle sur les composante connexes par ordre croissantes
c       --------------------------------------------------------
        do 140 k=nbc,1,-1
         i = m(k)
         i1 = nv(i-1)+1
         i2 = nv(i)
         lg = i2-i1+1
         if(impre.le.-7)
     +       write(nfout,*) k,' composante ',i,',lg=',lg,',i1,i2=',i1,i2
         if(impre.le.-8)
     +       write (nfout,5555)' ',(nv(i),i=i1,i2)
         h0=0
         l0=0
         do 90 j=0,p
          wh(j)=nn(j)
          wl(j)=nn(j)
90       continue
         do 100 i=i1,i2
           s = nv(i)
           wh(  nx(s)) = wh(  nx(s))+1
           wl(p-ny(s)) = wl(p-ny(s))+1
100      continue
         do 110 j=0,p
          if(wh(j).ne.nn(j))  h0 = max(wh(j),h0)
          if(wl(j).ne.nn(j))  l0 = max(wl(j),l0)
110      continue
         if(h0.lt.l0 .or. (h0.eq.l0 .and. mxcanx.le.mxcany) ) then
           if(impre.le.-2) write(nfout,*)
     +       '         h0 = ',h0,',l0 = ',l0,'  ------- XXXX --------'
          do 120 i=i1,i2
            s = nv(i)
            r(s)=-nx(s)
            nn(-r(s)) = nn(-r(s))+1
120       continue
         else
           if (impre.le.-2) write(nfout,*)
     +       '         h0 = ',h0,',l0 = ',l0,'  ------- YYYY --------'
           do 130 i=i1,i2
            s = nv(i)
            r(s)=-p+ny(s)
            nn(-r(s)) = nn(-r(s))+1
130        continue
         endif
140     continue
      endif
c     on met les nouveaux niveaux de la descendance optimiser dans nn
c     -----------------------------------------------------------------
      do 150 i=1,n
       if(r(i).gt.0) then
         nn(i)=-1
       elseif(r(i).eq.rien) then
         nn(i)=-2
       else
         nn(i)=-r(i)
       endif
150   continue
      if(impre.le.-10)write (nfout,5555)' nn(i)=',(nn(i),i=1,n)
5555  format('            --------   ',a,/,5(15x,10(i5)/))
      end
