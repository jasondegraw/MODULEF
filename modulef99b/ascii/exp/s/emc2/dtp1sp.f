      real function dtp1sp(p1,sp,ptt)
      real p1(0:3)
      integer sp,ptt
c
c     retourne la distance entre le point p1 et la spline d'adresse sp
c     (on recherche la distance min aux segments reliants les points
c      de definition)
c     elle retourne aussi dans ptt le pointeur sur le cons dont le car
c     pointe sur le premier point du segment le plus proche de x,y
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer pt,pt1,preced
      real ss(0:5),dist
 
      real dtp1xx
      external dtp1xx
 
      dtp1sp=infini
      ptt=nil
      if(bd(0,sp).ne.spline)then
        return
      endif
      ss(0)=segmen
      pt=bd(2,sp)
      if(pt.ne.nil)then
        pt1=car(pt)
        ss(1)=bd(1,pt1)
        ss(2)=bd(2,pt1)
        preced=pt
        ptt=preced
        pt=cdr(pt)
1       continue      
        if(pt.ne.nil)then
          pt1=car(pt)
          ss(3)=bd(1,pt1)
          ss(4)=bd(2,pt1)
          dist=dtp1xx(p1,ss)
          if(dist.lt.dtp1sp)then
            dtp1sp=dist
            ptt=preced
          endif
          ss(1)=ss(3)
          ss(2)=ss(4)
          preced=pt
          pt=cdr(pt)
          goto 1
        endif
      endif
      return
      end
