      subroutine bonoff(ptbut,etaon)
      integer ptbut
      logical etaon
c     affect etaon a l'etat onoff
c     et fait un affichage si il y a lieu
c     en in:
c       ptbut = pointeur sur bouton
c       etaon = etat onoff
       include 'boutons.ins'
       include 'external_boutons.ins'
C ======================================================================
      logical draw

      if(ptbut.le.0)return
      draw=.false.
      if(onoff(ptbut).neqv.etaon)then
        draw=.true.
      endif
      onoff(ptbut) =etaon
      if(draw)call butaff(ptbut)
      end
