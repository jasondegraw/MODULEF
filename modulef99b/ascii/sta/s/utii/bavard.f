      SUBROUTINE BAVARD(ITAUX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : MODIFIER LE TAUX D'IMPRESSION DES S.P. MODULEF (BAVARDAGE)
C
C PARAMETRE D'ENTREE :
C     ITAUX : TAUX D'IMPRESSION DESIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 BUFFER
      WRITE (BUFFER,'(I4)') ITAUX
      CALL LIBCOM('BAVARDAGE ' // BUFFER)
      END
