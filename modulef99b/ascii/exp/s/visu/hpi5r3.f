      subroutine hpi5r3(criter,record1,record2,record3,record4
     + ,record5,record6,n)
      integer n
      integer record1(n),record2(n),record3(n),record4(n),record5(n)
      real record6(3,n)
      real criter(n)
c     tri selon les valeurs de criter croissantes
c     recordx suit le reordonnancement
c--------------------------------------------------------------
      integer i,l,r,j,k
      integer rec1,rec2,rec3,rec4,rec5
      real rec6(3)
      real crit
c      
      if(n.le.1)then
        return
      endif
      l=n/2+1
      r=n
2     if(l.le.1)goto 20
      l=l-1
      rec1=record1(l)
      rec2=record2(l)
      rec3=record3(l)
      rec4=record4(l)
      rec5=record5(l)
      do k=1,3
        rec6(k)=record6(k,l)
      enddo
      crit=criter(l)
      goto 3
20    continue
      rec1=record1(r)
      rec2=record2(r)
      rec3=record3(r)
      rec4=record4(r)
      rec5=record5(r)
      do k=1,3
        rec6(k)=record6(k,r)
      enddo
      crit=criter(r)
      record1(r)=record1(1)
      record2(r)=record2(1)
      record3(r)=record3(1)
      record4(r)=record4(1)
      record5(r)=record5(1)
      do k=1,3
        record6(k,r)=record6(k,1)
      enddo
      criter(r)=criter(1)
      r=r-1
      if(r.eq.1)goto 999
3     j=l
4     i=j
      j=2*j
      if(j.lt.r)then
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
      record3(i)=record3(j)
      record4(i)=record4(j)
      record5(i)=record5(j)
      do k=1,3
        record6(k,i)=record6(k,j)
      enddo
      criter(i)=criter(j)
      goto 4
8     continue
      record1(i)=rec1
      record2(i)=rec2
      record3(i)=rec3
      record4(i)=rec4
      record5(i)=rec5
      do k=1,3
        record6(k,i)=rec6(k)
      enddo
      criter(i)=crit
      goto 2
999   continue
      record1(1)=rec1
      record2(1)=rec2
      record3(1)=rec3
      record4(1)=rec4
      record5(1)=rec5
      do k=1,3
        record6(k,1)=rec6(k)
      enddo
      criter(1)=crit
      end
