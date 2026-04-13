      subroutine core_colmap(red, grn, blu, nbcolo, icoulf, color)
c***********************************************************************
c****           subroutine core_colmap
c****           ----------------------
c***********************************************************************
c****    but:        initialiser la table des couleurs
c****    ----
c        color = couleur par defaut d'ecriture
c***********************************************************************
c****    programmeur:    m. lapointe
c                        a. golgolab inria fevrier 1989
c***********************************************************************
      real red(0:nbcolo-1), grn(0:nbcolo-1), blu(0:nbcolo-1)
      include '/usr/include/f77/usercore77.h'
      integer vsurf, color
      common /sunsurf/ vsurf(vwsurfsize), xysun(16)
c
c     couleurs des differents fonds a l'initialisation
      real coulf(3,0:6)
      data coulf /0.,0.,0.,   1.,1.,1.,      .75,.75,.75,
     +            .8,1.,1.,   .95,.95,.75,   .99,.75,.7,   .9,.8,.7/
c
c     couleurs des differents textes a l'initialisation
      real coult(3,0:6)
      data coult /1.,1.,1.,   0.,0.,0.,   1.,.5,.5,   12*0./
c
      if ( nbcolo .eq. 2 ) then
c        --- patterns noir et blanc de sun n&b ----
c        blanc:
         red(0) = 0.2667
         grn(0) = 0.4001
         blu(0) = 0.8001
c        noir:
         red(1) = 0.
         grn(1) = 0.2667
         blu(1) = 0.3882
         color = 1
      else
        call zcolor(red(1),grn(1),blu(1),nbcolo-1)
        red(0) = coulf(1,icoulf)
        grn(0) = coulf(2,icoulf)
        blu(0) = coulf(3,icoulf)
        color = zfndtc(coult(1,icoulf),coult(2,icoulf),coult(3,icoulf),
     +                 r,v,b,nbcolo)
      endif
c
      call defcolorindices(vsurf, 0, nbcolo-1, red, grn, blu)
      end
