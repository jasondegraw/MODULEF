      SUBROUTINE NCODE (NC,IBUF,NBC,FNP)
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      CHARACTER*16 M,IBUF
      CHARACTER*1 M1
C
      IF (NC .EQ. -1) THEN
         IFNP = FNP
         WRITE (M, '(I16)') IFNP
         DO 15 IDEBUT=1,16
            IF (M(IDEBUT:IDEBUT).NE.' ' .AND. M(IDEBUT:IDEBUT).NE.'0')
     +      GO TO 100
   15    CONTINUE
         IDEBUT = 16
C
      ELSE
         WRITE (M1, '(I1)') MIN(9,ABS(NC))
         IF (NC .GT. -1) THEN
            WRITE (M, '(F16.' // M1 // ')') FNP
         ELSE
            WRITE (M, '(E16.' // M1 // ')') FNP
         END IF
         DO 35 IDEBUT=1,16
            IF (M(IDEBUT:IDEBUT) .NE. ' ') GO TO 100
   35    CONTINUE
         IDEBUT = 16
      END IF
  100 CONTINUE
      NBC=17-IDEBUT
      IBUF=M(IDEBUT:16)
      END
