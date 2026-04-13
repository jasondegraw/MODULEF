      SUBROUTINE L1NLDF (NUREFC,LOXN,DF)
C
C***********************************************************************
C     BUT : LEGIR LOS CARGAMENTS PER UNA LINHA DE RARA.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL         LOXN(1)
      INTEGER         NUREFC(1)
      REAL            DF(2,1)
      COMMON /CTFAIO/ CTFAI1(4),NUMERO
C
      NUMERO = 3
      CALL LEGENT (NUREFC(1))
      NUMERO = 4
      CALL RESPON (LOXN(1))
      NUMERO = 5
      IF (LOXN(1))  NUMERO = 6
      CALL LEGREA (DF(1,1))
      NUMERO = 7
      IF (LOXN(1))  NUMERO = 8
      CALL LEGREA (DF(2,1))
C
      END
