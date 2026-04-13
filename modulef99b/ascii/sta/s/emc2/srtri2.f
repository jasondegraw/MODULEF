      subroutine srtri2(criter,record1,record2,n)
      integer n,record1(n),record2(n)
      real criter(n)
c
c     trie selon les valeurs de criter croissantes
c     record1 et record2 suivent le reordonnancement
c
      integer l,r,j,i
      integer rec1,rec2
      real crit
c-bug -O sur hp9000-700
      save 
c
c      print*,'heapii: on trie',n,' objets'
 
      if(n.le.1)then
        return
      endif
c      print *,'E',n,criter,':',record1,':',record2
      l=n/2+1
      r=n
2     if(l.le.1)goto 20
      l=l-1
      rec1=record1(l)
      rec2=record2(l)
      crit=criter(l)
      goto 3
20    continue
      rec1=record1(r)
      rec2=record2(r)
      crit=criter(r)
      record1(r)=record1(1)
      record2(r)=record2(1)
      criter(r)=criter(1)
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
5     if(criter(j).lt.criter(j+1))j=j+1
6     if(crit.ge.criter(j))goto 8
      record1(i)=record1(j)
      record2(i)=record2(j)
      criter(i)=criter(j)
      goto 4
8     continue
      record1(i)=rec1
      record2(i)=rec2
      criter(i)=crit
      goto 2
999   continue
      record1(1)=rec1
      record2(1)=rec2
      criter(1)=crit
C      print *,'S',n,criter,':',record1,':',record2
      end
