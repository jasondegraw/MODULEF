      SUBROUTINE LECTEU(IENTR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : MODIFIER L'UNITE D'ENTREE DES S.P. MODULEF (LECTEUR)
C
C PARAMETRE D'ENTREE :
C     IENTR : UNITE D'ENTREE DESIREE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 BUFFER
      WRITE (BUFFER,'(I4)') IENTR
      CALL LIBCOM('LECTEUR ' // BUFFER)
      END
