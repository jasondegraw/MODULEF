      SUBROUTINE LECSGR (TVCU,NBGROU,NBNOD,VCULOC)
C
C=======================================================================
C     BUT : LECTURE DES LIMITES ADMISES PAR SOUS-ZONES POUR LES
C           DEPLACEMENTS NORMAUX PAR ZONES DE CONTACT.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      INTEGER         NBGROU(NBZC),NBNOD(NBZC,NOE)
      REAL            TVCU(NBZC),VCULOC(NBZC,NOE)
      COMMON /CTFPAR/ CTFPA1,NOE,CTFPA2(3),NBZC,CTFPA3(9)
C
      CALL VTZERO (NBZC,NBGROU)
      DO 2 I=1,NBZC
      IF (TVCU(I).GT..99E15)  THEN
         CALL LIBENT (NBGR)
         NBGROU(I) = NBGR
         DO 1 J=1,NBGR
         CALL LIBENT (NBNOD (I,J))
         CALL LIBRSP (VCULOC(I,J))
    1    CONTINUE
      END IF
    2 CONTINUE
C
      END
