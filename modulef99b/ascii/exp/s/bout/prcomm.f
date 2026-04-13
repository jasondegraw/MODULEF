      subroutine prcomm(ptbut)
      integer ptbut
c     preparation d'un bouton de type "comment"
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
      external prsztx
      real prsztx
c ======================================================================
      nbline(ptbut)=0     ! nombre exacte de lignes 
      siztxt(ptbut)=prsztx(item(ptbut),litem(ptbut),nbline(ptbut)
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut),xycm(4,ptbut))

      end
