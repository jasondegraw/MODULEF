      SUBROUTINE LEGENT (ENTIER)
C
C***********************************************************************
C     BUT : LEGIR UN NOMBRE ENTIER A L'ESCRAN.
C-----------------------------------------------------------------------
C     PROGRAMMEUR J.-C. LATIL CNRS-LMA, MARSEILLE  JUIN 1989           :
C-----------------------------------------------------------------------
C
      CHARACTER*20    CADENA,EXPLIC(20)*660,QUESTI(20)*132
      LOGICAL         DUBERT
      INTEGER         ENTIER
      COMMON /PARLAR/ QUESTI,EXPLIC
      COMMON /CTFAIO/ CTFAI1,NF0,CTFAI2,LENGA,NUMERO
C
      LECTEU = IINFO ('L')
      IMPRIM = IINFO ('I')
      NORDRE = NUMERO+LENGA
C
    1 WRITE (IMPRIM,QUESTI(NORDRE))
    2 CADENA='                    '
      READ (LECTEU,'(A)')  CADENA
      L0 = INDEX (CADENA,'?')
      IF (L0.GT.0)  THEN
         WRITE (IMPRIM,EXPLIC(NORDRE))
         GOTO 1
      END IF
C
      BACKSPACE NF0
      WRITE (NF0,'(A)')  CADENA
      BACKSPACE NF0
      READ (NF0,*,ERR=3)  ENTIER
      RETURN
C
    3 CALL ERRORS (1,CADENA)
      GO TO 2
      END
