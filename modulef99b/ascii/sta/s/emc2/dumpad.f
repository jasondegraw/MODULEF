      subroutine dumpad(ad)
      integer ad
c     dump l'element d'adresse ad
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer pt
      real dx,dy,x2,y2
 
      if(bd(0,ad).eq.point)then
        print*,'POINT X=',bd(1,ad),' Y=',bd(2,ad)
      elseif(bd(0,ad).gt.point)then
        print*,'CERCLE R=',bd(0,ad),' X=',bd(1,ad),' Y=',bd(2,ad)
      elseif(bd(0,ad).eq.droite)then
        print*,'DROITE A=',bd(1,ad),' B=',bd(2,ad),' C=',bd(3,ad)
      elseif(bd(0,ad).eq.segmen)then
        print*,'SEGMENT X1,Y1=',bd(1,ad),bd(2,ad)
     +               ,' X2,Y2=',bd(3,ad),bd(4,ad)
      elseif(bd(0,ad).eq.arc)then
       dx=bd(3,ad)-bd(1,ad)
       dy=bd(4,ad)-bd(2,ad)
       x2=bd(1,ad)+dx*cos(bd(5,ad))-dy*sin(bd(5,ad))
       y2=bd(2,ad)+dx*sin(bd(5,ad))+dy*cos(bd(5,ad))
        print*,'ARC XC,YC=',bd(1,ad),bd(2,ad)
     +           ,' P1X,P1Y=',bd(3,ad),bd(4,ad)
     +           ,' P2X,P2Y=',x2,y2
     +           ,' ALPHA=',bd(5,ad)
      elseif(bd(0,ad).eq.spline)then
        print*,'SPLINE NB POINTS=',bd(1,ad)
        pt=bd(2,ad)
1       continue
        if(pt.ne.nil)then
          print*,'          PT CONTROL X,Y=',bd(1,car(pt)),bd(2,car(pt))
          pt=cdr(pt)
          goto 1
        endif
      else
        print*,'DUMPAD TYPE INCONNU ',bd(0,ad)
      endif
      return
      end
