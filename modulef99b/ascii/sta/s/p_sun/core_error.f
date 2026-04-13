      subroutine core_error(erreur,*)
c ======================================================================
c but: erreur dans le driver suncore
c ======================================================================
c entree: erreur = message d'erreur
c sortie : return1
c ======================================================================
c      a.golgolab inria fevrier 1989
c ======================================================================
c
      character*(*) erreur
      print*,'>> erreur driver suncore: '
      call reportrecenterr(ierr)
      call printerror(erreur,ierr)
      return 1
      end
