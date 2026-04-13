      SUBROUTINE CONVI(IIN,NC,BUFFER)
C
C CONVERSION D'UNE VALEUR ENTIERE EN UN CODE CARACTERE TEKTRO
C
      CHARACTER*(*) BUFFER
      I1 = IIN
      IF (I1 .GE. 0) THEN
         LI1 = 16
      ELSE
         I1  = -I1
         LI1 = 0
      END IF
C
      IF (I1 .LT. 16) THEN
         BUFFER(1:1) = CHAR(32 + LI1 + I1)
         NC = 1
      ELSE IF (I1 .LT. 1024) THEN
         BUFFER(1:1) = CHAR( (I1 - I1/1024*1024)/16 + 64 )
         BUFFER(2:2) = CHAR( I1 - I1/16*16 + 32 + LI1 )
         NC = 2
      ELSE
         BUFFER(1:1) = CHAR( I1/1024 + 64 )
         BUFFER(2:2) = CHAR( (I1 - I1/1024*1024)/16 + 64 )
         BUFFER(3:3) = CHAR( I1 - I1/16*16 + 32 + LI1 )
         NC = 3
      END IF
      END
