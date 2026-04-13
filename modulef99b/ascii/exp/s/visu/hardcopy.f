      subroutine hardcopy(outfil,chx)
      integer outfil,chx
c     en noir et blanc:
c          chx = 1  -->  LASER_WRITER
c          chx = 2  -->  V80
c     en couleur:
c          chx = 1  -->  T4692
c          chx = 2  -->  SPECTRUM
c     but : hardcopy de l'ecran sur un driver 
c=======================================================================
      call instxt(outfil,'DEBUT DU HARDCOPY ')                          #FR
c     call instxt(outfil,'BEGIN HARDCOPY ')                             #GB
      call afftxt(outfil)
      call hardcp(0,0)
      call instxt(outfil,'FIN DU HARDCOPY')                             #FR
c     call instxt(outfil,'END HARDCOPY')                                #GB
      call afftxt(outfil)
      end
