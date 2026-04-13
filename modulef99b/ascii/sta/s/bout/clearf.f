      subroutine clearf(ptbut)
      integer ptbut
c     efface le bouton pointe par ptbut avec sa couleur du fond de son etat
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
c======================================================================
      integer colfnd,coltxt
       
      if(ptbut.le.0)return
      call clip(.false.)
      call colbut(ptbut,colfnd,coltxt)
      call thick(epais)
      call debfac(0)
        call drwrec(ptbut,colfnd)
      call finfac
c      call update
      call modulf(ptbut)
      end
