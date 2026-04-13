      real function lgqnu(buf,status,ptout)
      character*(*) buf
      integer status,ptout
c    en in:
c        buf    =  chaine a decoder, toute affectation
c                  d'une expression fortran ou expression
c         ptout = pointeur sur bouton outxt ou 0
c    en out:
c        lgqnu = valeur de la chaine
c       status = 0 si O.K.
c========================================================
      external lganal,lgacti
      logical lgacti
      real lganal

      lgqnu=lganal(lgacti,buf,status,ptout)
      end
