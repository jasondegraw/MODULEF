      subroutine drwrec(ptbut,coul)
      integer ptbut,coul
c     trace d'un rectangle entourant un bouton  en couleur coul
c     en in:
c       ptbut = pointeur sur bouton
c       coul = couleur
       include 'boutons.ins'
c ======================================================================
      if(ptbut.le.0)return
      call ligh3(-1,-1,coul)
      call linsrn(xycm(1,ptbut),xycm(3,ptbut)
     +           ,xycm(2,ptbut),xycm(3,ptbut))
      call linsrn(xycm(2,ptbut),xycm(3,ptbut)
     +           ,xycm(2,ptbut),xycm(4,ptbut))
      call linsrn(xycm(2,ptbut),xycm(4,ptbut)
     +           ,xycm(1,ptbut),xycm(4,ptbut))
      call linsrn(xycm(1,ptbut),xycm(4,ptbut)
     +           ,xycm(1,ptbut),xycm(3,ptbut))
      end
