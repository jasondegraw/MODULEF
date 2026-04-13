      subroutine clrbut(ptbut,coul)
      integer ptbut,coul
c     efface le bouton pointe par ptbut avec la couleur coul
c     en in:
c       ptbut = pointeur sur bouton
c       coul = couleur
       include 'boutons.ins'
       include 'external_boutons.ins'
C ======================================================================
      if(ptbut.le.0)return
      call draw3(0)
      call debfac(0)
        call drwrec(ptbut,coul)
      call finfac
c      call update
      call thick(epais)
      call drwrec(ptbut,coul)
      call modulf(ptbut)
      end
