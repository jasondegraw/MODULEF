      subroutine hplx2r(criter,record,n)
      integer n
      real criter(2,n)
      integer record(n)
c     trie lexicographique selon les valeurs de criter(1,*) 
c     et criter(2,*) 
c          croissantes
c------------------------------------------------------------------
      integer l,r,j,i,rec
      real crit1,crit2
c            
      if(n.le.1)then
        return
      endif
      l=n/2+1
      r=n
2     if(l.le.1)goto 20
      l=l-1
      rec=record(l)
      crit1=criter(1,l)
      crit2=criter(2,l)
      goto 3
20    continue
      rec=record(r)
      crit1=criter(1,r)
      crit2=criter(2,r)
      record(r)=record(1)
      criter(1,r)=criter(1,1)
      criter(2,r)=criter(2,1)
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
5     if(criter(1,j).lt.criter(1,j+1))then
         j=j+1
      elseif (     criter(1,j).eq.criter(1,j+1)
     +        .and.criter(2,j).lt.criter(2,j+1)) then
         j=j+1
      endif    
6     if(crit1.gt.criter(1,j))goto 8
      if(crit1.eq.criter(1,j).and.crit2.ge.criter(2,j)) goto 8
      record(i)=record(j)
      criter(1,i)=criter(1,j)
      criter(2,i)=criter(2,j)
      goto 4
8     criter(1,i)=crit1
      criter(2,i)=crit2
      record(i)=rec
      goto 2
999   criter(1,1)=crit1
      criter(2,1)=crit2
      record(1)=rec
      end
