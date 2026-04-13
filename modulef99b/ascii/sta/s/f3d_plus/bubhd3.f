      subroutine bubhd3(tab,n)
      integer n,tab(n)
c     tri tab en mettant les plus faibles valeurs aux plus faibles indic
      logical flag
      if(n.le.1) return
      flag=.false.
      k=1
      mx=n-1
1     continue
      if(iabs(tab(k)).le.iabs(tab(k+1))) goto 2
      mem=tab(k)
      tab(k)=tab(k+1)
      tab(k+1)=mem
      flag=.true.
2     continue
      k=k+1
      if(k.le.mx) goto 1
      mx=mx-1
      if(.not.flag.or.(mx.lt.1)) return
      k=1
      flag=.false.
      goto 1
      end
