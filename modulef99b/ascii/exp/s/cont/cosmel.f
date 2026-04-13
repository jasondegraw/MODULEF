      SUBROUTINE COSMEL (M)
C
C***********************************************************************
C     BUT : RESOLUTION D'UN PROBLEME DE CONTACT/FROTTEMENT :
C           CARACTERISTIQUES DES MATERIAUX ET TABLEAUX ELEMENTAIRES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      INTEGER         M(*)
C
      IMPRE  = IINFO ('BAVARD')
      IMPRIM = IINFO ('I')
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(1X,72(''&'')/'' COSMEL : CARACTER
     .ISTIQUES DES MATERIAUX, MATRICES ELEMENTAIRES''///)')
C
C - - ACQUISITION DES DONNEES CONCERNANT LES CARACTERISTIQUES PHYSIQUES
C
      CALL CARFIS (M)
C
C - - CALCUL DES RIGIDITES ELEMENTAIRES : S.D. TAE-E
C
      CALL ANEMZO (M,3)
      CALL ANEMZO (M,4)
*
      CALL MATREL (M)
*
      CALL ACABAM (M,3,0)
      CALL ACABAM (M,4,0)
      CALL ACABAM (M,7,0)
C
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(//'' FIN DU MODULE COSMEL''/1X,72
     .(''&'')/)')
C
      END
