      subroutine hplx3i(crite,n)
      integer n,m
      integer crite(3,n)
c     trie lexicographique selon les valeurs de crite(1,*) 
C     et crite(2,*) 
c          croissantes
c------------------------------------------------------------------
      integer l,r,j,i
      integer crit1,crit2,crit3
c            
      if(n.le.1)then
        return
      endif
      l=n/2+1
      r=n
2     if(l.le.1)goto 20
      l=l-1
      crit1=crite(1,l)
      crit2=crite(2,l)
      crit3=crite(3,l)
      goto 3
20    continue
      crit1=crite(1,r)
      crit2=crite(2,r)
      crit3=crite(3,r)
      crite(1,r)=crite(1,1)
      crite(2,r)=crite(2,1)
      crite(3,r)=crite(3,1)
      r=r-1
      if(r.eq.1)goto 999
3     j=l
4     i=j
      j=2*j
      if(j-r.lt.0)then
        goto 5
      elseif(j.eq.r)then
        goto 6
      else
        goto 8
      endif
5     if(crite(1,j).lt.crite(1,j+1))then
         j=j+1
      elseif (     crite(1,j).eq.crite(1,j+1)
     +        .and.crite(2,j).lt.crite(2,j+1)) then
         j=j+1
      elseif (     crite(1,j).eq.crite(1,j+1)
     +        .and.crite(2,j).eq.crite(2,j+1)
     +        .and.crite(3,j).lt.crite(3,j+1)) then
         j=j+1
      endif    
6     if(crit1.gt.crite(1,j))goto 8
      if(crit1.eq.crite(1,j).and.crit2.gt.crite(2,j)) goto 8
      if(     crit1.eq.crite(1,j)
     +   .and.crit2.eq.crite(2,j)
     +   .and.crit3.ge.crite(3,j)) goto 8
      crite(1,i)=crite(1,j)
      crite(2,i)=crite(2,j)
      crite(3,i)=crite(3,j)
      goto 4
8     crite(1,i)=crit1
      crite(2,i)=crit2
      crite(3,i)=crit3
      goto 2
999   crite(1,1)=crit1
      crite(2,1)=crit2
      crite(3,1)=crit3
      end
