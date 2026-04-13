      SUBROUTINE REMVAL (NUREF,VBDL1,VBDL2,NOFR,RVAL,DVAL)
C
C***********************************************************************
C     BUT : REMPLISSAGE DU TABLEAU VAL DES VALEURS DE BLOCAGE POUR LA
C           CONSTRUCTION DE LA S.D. BDCL. POUR LES REFERENCES DE BLOCAGE
C           EN X ET Y, VOIR COMMENTAIRE DE RMNOFR.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER          NOFR(2,NBFR)
      REAL             RVAL(NBFR)
      DOUBLE PRECISION DVAL(NBFR)
      COMMON /CTFMMG/  IBID2,CTFMM1(6),NBRFX,NBRFY,NTYPE,NBFR
C
      IF (NTYPE.EQ.5)  THEN
         IF (ABS (VBDL1).GT.1.E-15)  THEN
            DO 1 I=1,NBRFX
            IF (NOFR(1,I).EQ.NUREF)  DVAL(I) = DBLE (VBDL1)
    1       CONTINUE
         END IF
         IF (ABS (VBDL2).GT.1.E-15)  THEN
            DO 2 I=NBRFX+1,NBFR
            IF (NOFR(1,I).EQ.NUREF)  DVAL(I) = DBLE (VBDL2)
    2       CONTINUE
         END IF
      ELSE
         IF (ABS (VBDL1).GT.1.E-15)  THEN
            DO 3 I=1,NBRFX
            IF (NOFR(1,I).EQ.NUREF)  RVAL(I) = VBDL1
    3       CONTINUE
         END IF
         IF (ABS (VBDL2).GT.1.E-15)  THEN
            DO 4 I=NBRFX+1,NBFR
            IF (NOFR(1,I).EQ.NUREF)  RVAL(I) = VBDL2
    4       CONTINUE
         END IF
      END IF
C
      END
