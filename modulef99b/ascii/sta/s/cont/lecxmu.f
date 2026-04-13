      SUBROUTINE LECXMU (RMU)
C
C=======================================================================
C     BUT : LECTURE DES COEFFICIENTS DE FROTTEMENT POUR UN PROBLEME DE
C           CONTACT AVEC FROTTEMENT DE TRESCA.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      REAL            RMU(NBZF)
      COMMON /CTFPAR/ CTFPA1(6),NBZF,CTFPA2(8)
C
      DO 1 I=1,NBZF
      CALL LIBRSP (RMU(I))
    1 CONTINUE
C
      END
