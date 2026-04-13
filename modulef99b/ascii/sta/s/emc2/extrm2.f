      subroutine extrm2(i,x1,y1,x2,y2)
      integer i
      real x1,y1,x2,y2
c
c     renvoie dans x1,y1,x2,y2 les coord des 2 extremitees de
c     l'element d'adresse i dans la bd
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      real dx,dy
      integer pt,pt1
 
      if(i.eq.nil)then
        call scrtch('EXTRM2:ERREUR ADRESSE=NIL')
        return
      elseif(bd(0,i).eq.arc)then
        x1=bd(3,i)
        y1=bd(4,i)
        dx=bd(3,i)-bd(1,i)
        dy=bd(4,i)-bd(2,i)
        x2=bd(1,i)+dx*cos(bd(5,i)) - dy*sin(bd(5,i))
        y2=bd(2,i)+dx*sin(bd(5,i)) + dy*cos(bd(5,i))
      elseif(bd(0,i).eq.segmen)then
        x1=bd(1,i)
        y1=bd(2,i)
        x2=bd(3,i)
        y2=bd(4,i)
      elseif(bd(0,i).eq.point)then
        x1=bd(1,i)
        y1=bd(2,i)
        x2=bd(1,i)
        y2=bd(2,i)
      elseif(bd(0,i).eq.spline)then
        pt=bd(2,i)
        pt1=car(pt)
        x1=bd(1,pt1)
        y1=bd(2,pt1)
        pt=last(pt)
        pt1=car(pt)
        x2=bd(1,pt1)
        y2=bd(2,pt1)
      else
        call scrtch('EXTRM2:MAUVAIS TYPE D''ELEMENT')
        print*,bd(0,i)
      endif
      return
      end
