      SUBROUTINE LECGIN (GINIT)
C
C=======================================================================
C     BUT : LECTURE DES SEUILS DE GLISSEMENTS INITIAUX POUR UN
C           PROBLEME DE CONTACT AVEC FROTTEMENT DE TRESCA.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      REAL            GINIT(NBCOEF)
      COMMON /CTFPAR/ CTFPA1(8),NBCOEF,CTFPA2(6)
C
      DO 1 I=1,NBCOEF
      CALL LIBRSP (GINIT(I))
    1 CONTINUE
C
      END
