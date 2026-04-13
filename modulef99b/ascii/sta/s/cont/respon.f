      SUBROUTINE RESPON (LOGIC)
C
C***********************************************************************
C     BUT : TRANSFORMACION D'UNA RESPONSA OC/NON EN VARIABLA LOGICA.
C     ARGUMENT DE SORTIDA :
C     ---------------------
C     LOGIC  : VARIABLA LOGICA QUE PREN LA VALOR :
C              .TRUE.  QUORA LOG = 'O' O 'O' O (RETORN),
C              .FALSE. QUORA LOG = 'N' O 'N'.
C-----------------------------------------------------------------------
C     PROGRAMMEUR J.-C. LATIL CNRS-LMA, MARSEILLE  OCTOBRE 1989        :
C-----------------------------------------------------------------------
C
      CHARACTER       CADENA*20,EXPLIC(20)*660,LOG*1,QUESTI(20)*132
      LOGICAL         LOGIC
      COMMON /PARLAR/ QUESTI,EXPLIC
      COMMON /CTFAIO/ CTFAI1(3),LENGA,NUMERO
C
      LECTEU = IINFO ('L')
      IMPRIM = IINFO ('I')
      NORDRE = NUMERO+LENGA
C
    1 WRITE (IMPRIM,QUESTI(NORDRE))
    2 READ  (LECTEU,'(A)')  CADENA
      LOG = ' '
      DO 3 I=1,20
      IF (CADENA(I:I).NE.' ')  THEN
         LOG = CADENA(I:I)
         GO TO 4
      END IF
    3 CONTINUE
    4 IF (LOG.EQ.'?')  THEN
         WRITE (IMPRIM,EXPLIC(NORDRE))
         GOTO 1
      END IF
C
      IF (LOG.EQ.' ' .OR. LOG.EQ.'O' .OR. LOG.EQ.'O')  THEN
         LOGIC = .TRUE.
      ELSE IF (LOG.EQ.'N' .OR. LOG.EQ.'N')  THEN
         LOGIC = .FALSE.
      ELSE
         CALL ERRORS (3,CADENA)
         GOTO 2
      END IF
      END
