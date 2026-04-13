      SUBROUTINE LECTVC (TVCU,NBSSZ)
C
C=======================================================================
C     BUT : LECTURE DES LIMITES ADMISES POUR LES DEPLACEMENTS NORMAUX
C           PAR ZONES DE CONTACT.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      REAL            TVCU(NBZC)
      COMMON /CTFPAR/ CTFPA1(5),NBZC,CTFPA2(9)
C
      NBSSZ = 0
      DO 1 I=1,NBZC
      CALL LIBRSP (TVCU(I))
      IF (TVCU(I).GT..99E15)  NBSSZ = NBSSZ + 1
    1 CONTINUE
C
      END
