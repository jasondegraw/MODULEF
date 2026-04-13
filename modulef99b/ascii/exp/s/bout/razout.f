      subroutine razout(ptbut)
      integer ptbut
c     vide le outxt pointe par ptbut
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
C ======================================================================
      integer i,j

      j=bastxt(ptbut)       ! ligne du bas 
      do i=1,nbline(ptbut)
        llnum(j)=0
      enddo
      call afoutx(ptbut)  ! affiche  le fond ( on efface tout )
      end
