      SUBROUTINE DENSIT (LISREF,LOXN,DF)
C
C***********************************************************************
C     BUT : LECTURE DES DONNEES CARACTERISANT LES DENSITES LINEIQUES
C           DE FORCES, PAR NUMEROS DE REFERENCE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AVRIL 1990                   :
C-----------------------------------------------------------------------
C
      LOGICAL          LOXN(NBFRON)
      INTEGER          LISREF(NBFRON)
      REAL             DF(2,NBFRON)
      COMMON /CTFINT/  IBID1, CTFIN1(7),NBFRON,CTFIN2(2)
C
C - - LISTE DES NUMEROS DE REFERENCE DES PORTIONS DE FRONTIERE CHARGEES
C
      DO 1 I=1,NBFRON
      CALL LIBENT (LISREF(I))
    1 CONTINUE
C
C - - TYPES DE CHARGEMENTS (EN (X,Y) OU EN (N,T)) ET DENSITES DE CHARGES
C - - PAR NUMEROS DE REFERENCE
C
      DO 2 I=1,NBFRON
      CALL LIBLOG (LOXN(I))
      CALL LIBRSP (DF(1,I))
      CALL LIBRSP (DF(2,I))
    2 CONTINUE
C
      END
