       logical function drawd(d)
       real d(0:3)
c
c     trace la droite d
c
      integer x,y
      parameter(x=1,y=2)
c
      include 'emc2_cr8.ins'
c
c
       real msq(4),p1(2),p2(2)
       logical frejet,fclpp2
c
       drawd=.false.
       if(d(0).ne.droite)return
       call inqmsq(msq(1),msq(2),msq(3),msq(4))
       if(d(2).ne.0.)then
c        intersection avec msq(1)
         p1(x)=msq(1)
         p1(y)=-(d(3)+d(1)*p1(x))/d(2)
c        intersection avec msq(2)
         p2(x)=msq(2)
         p2(y)=-(d(3)+d(1)*p2(x))/d(2)
       elseif(d(1).ne.0.)then
c        intersection avec msq(3)
         p1(y)=msq(3)
         p1(x)=-(d(3)+d(2)*p1(y))/d(1)
c        intersection avec msq(4)
         p2(y)=msq(4)
         p2(x)=-(d(3)+d(2)*p2(y))/d(1)
       endif
       call scso2d(p1,p2,msq,frejet,fclpp2)
       drawd=.not.frejet
c      pour la fleche
       if(drawd)then
          call mov2to(p1(x),p1(y))
          call lin2to(p2(x),p2(y))
c        flechage du sens au milieu de p1 p2
         p1(x)=(p1(x)+p2(x))/2.
         p1(y)=(p1(y)+p2(y))/2.
c        direction de la droite
         p2(x)=d(2)/sqrt(d(1)*d(1)+d(2)*d(2))
         p2(y)=-d(1)/sqrt(d(1)*d(1)+d(2)*d(2))
         call drawfl(p1,p2)
       endif
       end
