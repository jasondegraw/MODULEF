      subroutine proutx(ptbut)
      integer ptbut
c     preparation d'un bouton de type "outxt"
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
c ======================================================================
      real dy

      if(ptbut.le.0)then
        return
      endif
c     calcul le nombre de lignes vues
      dy=xycm(4,ptbut)-xycm(3,ptbut)
      nbline(ptbut)=max( 1. , dy/(intrlg*siztxt(ptbut)) )
      nbline(ptbut)=min(nbline(ptbut), memtxt(ptbut))
      end
