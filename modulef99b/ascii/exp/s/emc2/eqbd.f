      logical function eqbd(c1,c2)
      real c1(0:3),c2(0:3)
c
c     eqbd= true si c1 et c2 sont a peut pres egaux
c
c
      include 'emc2_commons.ins'
c
c      print*,'eqbd:c1=',c1,' c2=',c2
      eqbd=.false.
      if(abs(c1(0)-c2(0)).gt.eps)then
c        print*,'eqbd= faux, types non egaux'
        return
      endif
      if(c1(0).eq.droite)then
        if(abs(c1(1)).le.epsilo)then
          eqbd=min(
     +       max(abs( c1(1)-c2(1)),abs( c1(2)-c2(2)))
     +      ,max(abs(-c1(1)-c2(1)),abs(-c1(2)-c2(2))) )
     +            .le.epsilo
     +       .and.abs( c1(3)-c2(3)).le.eps
     +       .and.abs(-c1(3)-c2(3)).le.eps
        else
          eqbd=max(abs(c1(1)-c2(1)),abs(c1(2)-c2(2)))
     +            .le.epsilo
     +         .and.abs(c1(3)-c2(3)).le.eps
        endif
      elseif(c1(0).gt.point)then
        eqbd=max(abs(c1(1)-c2(1)),abs(c1(2)-c2(2)))
     +           .le.epsilo
     +       .and.abs(c1(3)-c2(3)).le.eps
      else
        print*,'EQBD= FAUX, TYPE NON TRAITE'
      endif
c      if(eqbd)then
c        print*,'supports egaux:c1=',c1(0),c1(1),c1(2),c1(3)
c     +                      ,' c2=',c2(0),c2(1),c2(2),c2(3)
c      endif
      return
      end
