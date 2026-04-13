      SUBROUTINE RECCOD(CODE1,CODE2,NA,CODE,IND)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TROUVER CODE DANS CODE2 ET SORTIR IND , LE RANG DANS CODE1
C     ---
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     ..................................................................
      INTEGER CODE1(NA),CODE2(NA),CODE
C     ---   ( BESTIAL )   ---
      DO 1 J=1,NA
         IF ( CODE .EQ. CODE2(J) ) THEN
            IND = CODE1(J)
            RETURN
         END IF
    1 CONTINUE
      END
