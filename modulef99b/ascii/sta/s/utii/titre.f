      SUBROUTINE TITRE(CTITRE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : AFFECTER UNE VALEUR AU TITRE
C
C PARAMETRE D'ENTREE :
C     CTITRE : VALEUR A AFFECTER
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) CTITRE
      CHARACTER*80  BUFFER
      COMMON /TRAVA1/ NTITRE(20),IPAD(13)
C
      BUFFER = CTITRE
      READ (BUFFER,'(20A4)') NTITRE
      END
