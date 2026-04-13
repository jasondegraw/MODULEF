      subroutine qfen(recti,f,rect)
      real recti(4),rect(4),f(4)
c     Calcule le plus grand rectangle homologue a recti entrant dans f
c    en in:
c       recti = rectangle initial ( seuls les dx et dy sont importants )
c       f      = rectangle dans lequel il tiendra
c    en out:
c       rect = rect homologue a recti entrant dans f
c============================================================
      real dxf,dyf,dx,dy,hh,cxf,cyf
             
      dxf=(f(2)-f(1))/2.
      dyf=(f(4)-f(3))/2.
      cxf=(f(1)+f(2))/2.
      cyf=(f(3)+f(4))/2.

      dx=(recti(2)-recti(1))/2.
      dy=(recti(4)-recti(3))/2.
      
      hh=dy/dx
      if(hh .gt. dyf/dxf)then
        rect(1)=cxf-dyf/hh
        rect(2)=cxf+dyf/hh
        rect(3)=cyf-dyf
        rect(4)=cyf+dyf
      else
        rect(1)=cxf-dxf
        rect(2)=cxf+dxf
        rect(3)=cyf-dxf*hh
        rect(4)=cyf+dxf*hh
      endif
      end
