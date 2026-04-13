       logical function drawp(pp)
       real pp(0:3)
c
c      trace le point pp
c
c
      include 'emc2_commons.ins'
c
       real l
       logical tstrjt
       external tstrjt
c
       drawp=.false.
       if(pp(0).ne.point)return

       if(pp(1).gt.masque(2).or.pp(1).lt.masque(1)) return
       if(pp(2).gt.masque(4).or.pp(2).lt.masque(3)) return
       drawp=.true.

       if(appli.eq.apli3) then
         call drw3tx(.3,0.,0)
         call txt2d('*',1,pp(1),pp(2))
       else 
c      longueur de la croix = 1/200 de l'ecran
       l=(masque(2)-masque(1))/200.

       call mov2to(pp(1)-l,pp(2)-l)
       call lin2to(pp(1)+l,pp(2)+l)
c       drawp=drawp.and.(.not.tstrjt(0))
       call mov2to(pp(1)-l,pp(2)+l)
       call lin2to(pp(1)+l,pp(2)-l)
c       drawp=drawp.and.(.not.tstrjt(0))
       endif
       end
