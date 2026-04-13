       subroutine ptangc(pp,pp1,ad,pj)
       real pp(0:5),pp1(0:5),pj(0:3)
       integer ad
c
c      on sort pj la deuxieme extremitee du segment tangent a bd(ad) en
c      allant de pp a pj dans le sens de bd(ad)
c      pp1 est le support de bd(ad)
c
      include 'emc2_commons.ins'
c
       real pptg(0:5),tg(0:2),dist
c
c       print*,'on calcul la tangente en ce point a la contrainte'
       call ptgcc(pptg,pp,pp1,0.)
       if(pptg(0).eq.vide)then
         call scrtch('ERREUR:PTANGC:PEUT PAS CALCULER LE POINT DE'
     +            // ' TANGENCE')
         pptg(1)=pp(1)
         pptg(2)=pp(2)
       endif
       tg(0)=point
       tg(1)=-(pptg(2)-bd(2,ad))
       tg(2)=+(pptg(1)-bd(1,ad))
       dist=sqrt(tg(1)**2+tg(2)**2)
       tg(1)=tg(1)/dist
       tg(2)=tg(2)/dist
       if(bd(0,ad).eq.arc)then
c        la contrainte est un arc, le segment va aller dans son sens
c        tangente au point pptg de l'arc orientee dans son sens
         if(bd(5,ad).lt.0.)then
            tg(1)=-tg(1)
            tg(2)=-tg(2)
         endif
       endif
       pj(1)=pptg(1)+tg(1)*distan
       pj(2)=pptg(2)+tg(2)*distan
       return
       end
