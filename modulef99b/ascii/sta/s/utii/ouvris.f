      SUBROUTINE OUVRIS(UNIT,FILE,SPEC,RECL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     OUVRIR UN FICHIER   (OPEN)
C     CE SOUS-PROGRAMME EST ANALOGUE A OUVRIR, MAIS SANS LE PARAMETRE
C     IOSTAT (CODE D'ETAT DU SYSTEME D'ENTREES/SORTIES)
C     SI IOSTAT /= 0, ARRET DE L'EXECUTION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - MARS 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IMPLICIT INTEGER (A-Z)
      CHARACTER*(*) FILE,SPEC
      CALL OUVRIR(UNIT,FILE,SPEC,RECL,IOSTAT)
      IF (IOSTAT.NE.0) CALL ARRET(IOSTAT)
      END
