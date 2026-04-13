      subroutine afecra(ptbut)
      integer ptbut
c     affiche un bouton de type "tecran"
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
c ======================================================================
      integer colfnd,coltxt

      if(.not.affic(ptbut))return
c      call commen('AFFICHE BOUTON ECRAN')
      call clip(.false.)
      call colbut(ptbut,colfnd,coltxt)
      if(desbut(ptbut))then
        call draw3(0) ! trait continu 
        call thick(epais) 
      else
        call draw3(2) ! trait pointille 
        call thick(mince) 
      endif
      call debfac(0)
        call drwrec(ptbut,colfnd)
      call finfac
c      call update
      call drwrec(ptbut,coltxt)
      call modulf(ptbut)
c      call commen('FIN AFFICHE BOUTON ECRAN')
      end
