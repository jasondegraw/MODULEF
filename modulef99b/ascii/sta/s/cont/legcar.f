      SUBROUTINE LEGCAR (CADENA)
C
C***********************************************************************
C     BUT : LEGIR UNA CADENA DE CARACTERS A L'ESCRAN.
C-----------------------------------------------------------------------
C     PROGRAMMEUR J.-C. LATIL CNRS-LMA, MARSEILLE  JUIN 1989           :
C-----------------------------------------------------------------------
C
      CHARACTER       CADENA*(*),EXPLIC(20)*660,QUESTI(20)*132
      COMMON /PARLAR/ QUESTI,EXPLIC
      COMMON /CTFAIO/ CTFAI1(3),LENGA,NUMERO
C
      LECTEU = IINFO ('L')
      IMPRIM = IINFO ('I')
      NORDRE = NUMERO+LENGA
C
    1 WRITE (IMPRIM,QUESTI(NORDRE))
      READ (LECTEU,'(A)')  CADENA
      L0 = INDEX (CADENA,'?')
      IF (L0.GE.1 .AND. L0.LE.5)  THEN
         WRITE (IMPRIM,EXPLIC(NORDRE))
         GO TO 1
      END IF
C
      END
