      subroutine prbut(ptbut)
      integer ptbut
c     preparation d'un bouton de type "but"
c     en in:
c       ptbut = pointeur sur bouton
      include 'boutons.ins'
      external prsztx
      real prsztx
c ======================================================================
      real szt

      nbline(ptbut)=0 ! compte exacte de lignes 
      szt= prsztx(item(ptbut),litem(ptbut),nbline(ptbut)
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut),xycm(4,ptbut))
      siztxt(ptbut)=min(siztxt(ptbut),szt)
      end
