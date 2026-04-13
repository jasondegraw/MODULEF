      SUBROUTINE IMPRIM(ISORT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : MODIFIER L'UNITE DE SORTIE DES S.P. MODULEF (IMPRIMANTE)
C
C PARAMETRE D'ENTREE :
C     ISORT : UNITE DE SORTIE DESIREE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 BUFFER
      WRITE (BUFFER,'(I4)') ISORT
      CALL LIBCOM('IMPRIMANTE ' // BUFFER)
      END
