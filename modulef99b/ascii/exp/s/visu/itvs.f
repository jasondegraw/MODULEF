      subroutine itvs(p,v,p1,p2,pt,res,out)
      real p(2),v(2),p1(2),p2(2),pt(2)
      integer res,out
c     pt=intersection de la 1/2 droite p,v avec le segment p1,p2
c     res=0 si ok ,  #0 si pas intersection
c     si res=0  out= 0  pt sur segment
c                  = 1  pt sur p1
c                  = 2  pt sur p2

      double precision d(3),dd(3),l,ps1,ps2,det
       
      res=1
      out=0
c     equation droite   p,v
      d(1)=v(2)
      d(2)=-v(1)
      d(3)=p(2)*v(1)-p(1)*v(2)
c     equation droite p1,p2
      dd(1)=p2(2)-p1(2)
      dd(2)=-p2(1)+p1(1)
      dd(3)=p1(2)*p2(1)-p1(1)*p2(2)
     
      det=d(1)*dd(2)-d(2)*dd(1)
      if(det.eq.0.)then
        return
      endif
c     puissance de p1 /d
      ps1=d(1)*p1(1)+d(2)*p1(2)+d(3)  
c     puissance de p2 /d
      ps2=d(1)*p2(1)+d(2)*p2(2)+d(3)  
      if(ps1*ps2.lt.0.)then  ! intersection posible
c       point possible
        l=ps1/(ps1-ps2)
        pt(1)=p1(1)+l*(p2(1)-p1(1))
        pt(2)=p1(2)+l*(p2(2)-p1(2))
c       pt est-il sur la 1/2 droite
        if((pt(1)-p(1))/v(1).ge.0.)then
          res=0
        endif
      elseif(ps1*ps2.eq.0.)then  ! intersection sur extremitee segment
        if(ps1.eq.0.)then
          pt(1)=p1(1)
          pt(2)=p1(2)
          out=1
        else
          pt(1)=p2(1)
          pt(2)=p2(2)
          out=2
        endif
c       pt est-il sur la 1/2 droite
        if((pt(1)-p(1))/v(1).ge.0.)then
          res=0
        endif
      endif
      end
     
