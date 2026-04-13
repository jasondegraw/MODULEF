      subroutine drwbut(xyc,coul,epais1,epais2)
      integer coul
      real xyc(4),epais1,epais2
       include 'boutons.ins'
c ======================================================================
c     trace de la touche en couleur coul 
c      call commen('DEBUT DRWBUT')
        call thick(epais1)
        call ligh3(-1,-1,coul)
        call linsrn(xyc(1)+chanfr,xyc(3)
     +             ,xyc(2)-chanfr,xyc(3))
        call linsrn(xyc(2)-chanfr,xyc(3)
     +             ,xyc(2),xyc(3)+chanfr)
        call linsrn(xyc(2),xyc(3)+chanfr
     +             ,xyc(2),xyc(4)-chanfr)
        call linsrn(xyc(2),xyc(4)-chanfr
     +             ,xyc(2)-chanfr,xyc(4)) 
        call thick(epais2)
        call linsrn(xyc(2)-chanfr,xyc(4)
     +             ,xyc(1)+chanfr,xyc(4))
        call linsrn(xyc(1)+chanfr,xyc(4)
     +             ,xyc(1),xyc(4)-chanfr)
        call linsrn(xyc(1),xyc(4)-chanfr
     +             ,xyc(1),xyc(3)+chanfr)
        call linsrn(xyc(1)+chanfr,xyc(3)
     +             ,xyc(1),xyc(3)+chanfr)
c      call commen('FIN DRWBUT')
      end
