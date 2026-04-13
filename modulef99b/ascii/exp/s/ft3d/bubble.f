      subroutine bubble(tab,n)
      integer n,tab(n)
c     tri tab par valeur croissantes ( BUBBLE-SORT)
      logical flag
      integer k,mx,mem

      if(n.le.1)then
        return
      endif
      flag=.false.
      k=1
      mx=n-1
1     continue
      if(tab(k).gt.tab(k+1))then
        mem=tab(k)
        tab(k)=tab(k+1)
        tab(k+1)=mem
        flag=.true.
      endif
      k=k+1
      if(k.le.mx)then
        goto 1
      endif
      mx=mx-1
      if(.not.flag.or.(mx.lt.1))then
        return
      endif
      k=1
      flag=.false.
      goto 1
      end
