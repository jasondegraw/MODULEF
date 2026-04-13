      subroutine wtrace
c
c     ecrit la trace
c
      include 'emc2_commons.ins'
c
      integer i

      if(vlmenu.eq.coord)then
        write(trace,*)'''ECRAN           ''',' ''XXXX__YYYY''',x,y
      else
        i=index( txcase(nucase,numenu),'FINIR')
        if(i.eq.0)then
          write(trace,*)'''',txmenu(numenu),''''
     +                 ,' ''',txcase(nucase,numenu),'''',' 0. 0.'
        endif
      endif
      return
      end
