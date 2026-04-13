      SUBROUTINE ELASTI (M)
C
C***********************************************************************
C     BUT : RESOLUTION D'UN PROBLEME D'ELASTICITE PLANE OU DE
C           REVOLUTION, AVEC CONTACT ET FROTTEMENT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER    M(*)
C
C - - INITIALISATIONS
C
      CALL INITIA (M)
C
C - - EXPLOITATION DU MAILLAGE : TABLEAUX DE TRAVAIL
C
      CALL EXPNOP (M)
C
C - - CREATION DES S.D. MAIL ET COOR
C
      CALL CONSMC (M)
C
C - - DESCRIPTION DES CONDITIONS AUX LIMITES (S.D. BDCL)
C
      CALL CONSCL (M)
C
C - - DESCRIPTION DU CONTACT (S.D. CTFR)
C
      CALL CONTCT (M)
C
C - - CARACTERISTIQUES PHYSIQUES ET TABLEAUX ELEMENTAIRES (S.D. TAE)
C
      CALL COSMEL (M)
C
C - - PROCEDURE DE RESOLUTION : ASSEMBLAGES, SOLVEUR
C
      CALL ELALIN (M)
C
C - - SUPPRESSION DES FICHIERS INUTILES
C
      CALL DETTXM (M)
C
      END
