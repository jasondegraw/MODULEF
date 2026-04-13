      SUBROUTINE KONKAT(TAB,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ELIMINER LES DOUBLE DU TABLEAU ENTIER TAB
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER TAB(*)
C     ---   TRIER TAB   ---
      IF ( N .EQ. 1 ) RETURN
      CALL TRIEN1(TAB,N)
C     ---   COMPRESSER   ---
C      LONG = 0     OPTIM
      DO 1 J=1,N-1
         IF ( TAB(J) .EQ. TAB(J+1) ) THEN
            TAB(J+1) = 0
         END IF
    1 CONTINUE
      I = 0
      DO 2 J=1,N
         IF ( TAB(J) .EQ. 0 ) THEN
            TAB(I) = TAB(J-1)
         ELSE
            I = I + 1
            TAB(I) = TAB(J)
         END IF
    2 CONTINUE
      N = I
      END
