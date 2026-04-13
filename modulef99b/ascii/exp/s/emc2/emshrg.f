      subroutine emshrg (iop)
c     si bgptf = .true. => ou peut bouger les points frontieres
      include 'emc2_commons.ins'
      integer iop
      integer t,i,isd,isd1,isd2,iop1

      isd1 = 0
      isd2 = -1
      if(iop.eq.1) then
c        print *,' on doit tout regulariser'
        isd1 = 1
        isd2 = nbsd
      else
c        print *,' on doit  regulariser :',adrssd,adrtri,adrsom
        if(adrtri.eq.0) then
          call scrtch('on n''a rien designe')
        else
          if(vlmenu.eq.triang) then
c            print *,' regulariser un  triangle '
            if(adrtri.ne.0) then
              call emshr1 (1,nsea(1,adrtri),adrtri)
              call emshr1 (1,nsea(2,adrtri),adrtri)
              call emshr1 (1,nsea(3,adrtri),adrtri)
            endif
          elseif(vlmenu.eq.sousdo) then
            isd1 = adrssd
            isd2 = adrssd
c            print *,' regulariser un  sous domaine '
          elseif(vlmenu.eq.sommet) then
c            print *,' regulariser un sommet '
            if(refs(adrsom).eq.0.or.bgptf) then
              call emshr1 (1,adrsom,adrtri)
            else
              call scrtch(
     +             'on ne peut pas regulariser un point frontiere')
            endif
          else
            call scrtch('type de regularisation inconnue: pb grammaire')
            print *,'emshrg: type de regularisation inconnue'
     +             ,' pb grammaire'
          endif
        endif
      endif
      if(isd1.gt.isd2) return
      do 10 i=1,nbs
        work(i)=0
10    continue
      do 50 isd=isd1,isd2
       if(ptorsd(isd).eq.isd)then
         iop1 = 1
         if(refsd(isd).eq.videsd) iop1 = 0
         t=tetsd(isd)
20       continue
         if(t.ne.finsd) then
           if(nsea(1,t).gt.0) then
             do 30 i=1,3
              if(work(nsea(i,t)).eq.0) then
                work(nsea(i,t))=1
                call emshr1 (iop1,nsea(i,t),t)
              endif
30           continue
           endif
           t=reft(t)
           goto 20
         endif
       else
         if(iop.eq.1) call scrtch(
     +         'on ne peut regulariser que les sous domaines originaux')
         print *,'emshrg copie trf de ssd =',isd,ptorsd(isd),tetsd
       endif
50    continue
      end
