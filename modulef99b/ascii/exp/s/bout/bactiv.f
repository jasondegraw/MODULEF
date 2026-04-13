      subroutine bactiv(ptbut,etact)
      integer ptbut
      logical etact
c     affect etact a l'etat desbut
c     et fait un affichage si il y a lieu
c     en in:
c       ptbut = pointeur sur bouton
c       etact = etat desigantion
       include 'boutons.ins'
       include 'external_boutons.ins'
C ======================================================================
      logical draw

      if(ptbut.le.0)return
      draw=.false.
      if(desbut(ptbut).neqv.etact)then
        draw=.true.
      endif
      desbut(ptbut) =etact
      if(draw)call butaff(ptbut)
      end
