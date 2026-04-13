       logical function draws(sgm)
       real sgm(0:4)
c
c      trace le segment sgm (sgm(1),sgm(2)=point; sgm(3),sgm(4)=point)
c
      include 'emc2_commons.ins'
c
       external tstrjt
       logical tstrjt
c
       real p1(2),d1(2),dd
c         
       draws=.false.
       if(sgm(0).ne.segmen)return
       call mov2to(sgm(1),sgm(2))
       call lin2to(sgm(3),sgm(4))
       draws=.not.tstrjt(0)
       if(appli.eq.apli3) return
       if(.not.draws)return
c      pour le trace de la fleche en fin de segment et la marque en debu
       p1(1)=sgm(3)
       p1(2)=sgm(4)
       d1(1)=sgm(3)-sgm(1)
       d1(2)=sgm(4)-sgm(2)
       dd=sqrt(d1(1)**2+d1(2)**2)
       d1(1)=d1(1)/dd
       d1(2)=d1(2)/dd
       call drawfl(p1,d1)
       p1(1)=sgm(1)
       p1(2)=sgm(2)
       call drawmk(p1,d1)
       return
       end
