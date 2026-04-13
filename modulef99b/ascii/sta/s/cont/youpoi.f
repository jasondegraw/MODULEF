      SUBROUTINE YOUPOI (TENSEL,ENU,NLIG)
C
C***********************************************************************
C     BUT : CONSTITUTION DU TENSEUR DE L'ELASTICITE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      REAL             E,ENU(2,NMAT),NU
      DOUBLE PRECISION TENSEL(NLIG,NMAT)
      COMMON /CTFINT/  IBID1,NMAT,CTFIN1(9)
C
      CALL VTZERO (2*NLIG*NMAT,TENSEL)
      DO 1 IMAT=1,NMAT
      CALL LIBRSP (E )
      CALL LIBRSP (NU)
      ENU   (1,IMAT) = E
      ENU   (2,IMAT) = NU
      TENSEL(1,IMAT) = DBLE (E )
      TENSEL(2,IMAT) = DBLE (NU)
    1 CONTINUE
C
      END
