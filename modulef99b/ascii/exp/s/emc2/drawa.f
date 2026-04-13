      logical function drawa(aa)
      real aa(0:5)
c
c     trace l'arc aa (aa(1),aa(2)=centre; aa(3),aa(4)=point; aa(5)=angle
c
      include 'emc2_commons.ins'
c
       real r,sinus,cosinu,x0,y0,x1,y1,rr,dalpha,pp(2),dd(2)
       integer nbc,i
       external tstrjt
       logical tstrjt
c
       drawa=.false.
       if(aa(0).ne.arc)return
       r=sqrt( (aa(1)-aa(3))**2+(aa(2)-aa(4))**2 )
       if(r.lt.eps.or.abs(aa(5)).lt.epsilo)then
         print*,'DRAWA: TRACE IMPOSSIBLE,R=',r,' ANG=',abs(aa(5))
         return
       endif
       rr=r*(fentre(2)-fentre(1))/(masque(2)-masque(1))
       nbc=(30.*sqrt(rr/3)+2)*abs(aa(5)/(2.*pi))
       nbc=min(max(nbc,20),200)
       dalpha=aa(5)/nbc
       sinus =sin(dalpha)
       cosinu=cos(dalpha)
       call mov2to(aa(3),aa(4))
       x0=aa(3)-aa(1)
       y0=aa(4)-aa(2)
       do 1 i=1,nbc
         x1=x0*cosinu-y0*sinus
         y1=x0*sinus +y0*cosinu
         call lin2to(x1+aa(1),y1+aa(2))
         drawa=drawa.or.(.not.tstrjt(0))
         x0=x1
         y0=y1
1      continue
       if(appli.eq.apli3) return
       if(.not.drawa)return
c      pour le trace de la fleche
       dalpha=aa(5)
       sinus=sin(dalpha)
       cosinu=cos(dalpha)
       x0=aa(3)-aa(1)
       y0=aa(4)-aa(2)
c      position de la fleche en p (fin de l'arc) et de la marque en debu
       pp(1)=aa(1)+x0*cosinu-y0*sinus
       pp(2)=aa(2)+x0*sinus +y0*cosinu
       x0=pp(1)-aa(1)
       y0=pp(2)-aa(2)
       rr=sqrt(x0**2+y0**2)
       if(rr.lt.eps.or.abs(aa(5)).lt.epsilo)then
         return
       endif
       x0=x0/rr
       y0=y0/rr
       dd(1)=-y0
       dd(2)= x0
       if(aa(5).lt.0.)then
         dd(1)= y0
         dd(2)=-x0
       endif
       call drawfl(pp,dd)
       pp(1)=aa(3)
       pp(2)=aa(4)
       x0=pp(1)-aa(1)
       y0=pp(2)-aa(2)
       x0=x0/rr
       y0=y0/rr
       dd(1)=-y0
       dd(2)= x0
       call drawmk(pp,dd)
       return
       end
