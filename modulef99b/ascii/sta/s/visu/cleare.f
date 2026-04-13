      subroutine cleare(ptbut)
      integer ptbut
c     efface l'ecran pointe par ptbut avec sa couleur du fond de son etat
c     en in:
c       ptbut = pointeur sur bouton
      include 'td2d.ins'
c======================================================================
      integer colfnd,coltxt
       
      if(ptbut.le.0)return
c      call commen('CLEAR ECRAN')
      call clip(.false.)
      call thick(0.5)
      call debfac(0)
      if(stere)then
c        colfnd=0
        call drwrec(ptbut,0)
      else
        call colbut(ptbut,colfnd,coltxt)
        call drwrec(ptbut,colfnd)
      endif

      call finfac
c      call update
c      call commen('FIN CLEAR ECRAN')
      end
