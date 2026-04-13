      SUBROUTINE TRI4(ISOM,IS)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : ORDONNER ISOM DANS IS
C     ---   ( SI ISOM(4) = 0 , IS(4) = 0 )   ( SP DE COLIB2 )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL.G INRIA 1988
C     .................................................................
      INTEGER ISOM(4),ISAUV(4),IS(4)
C
      DO 10 I=1,4
         ISAUV(I) = ISOM(I)
   10 CONTINUE
      IS(4) = 0
      IS4   = ISOM(4)
    1 CONTINUE
      IF ( ISOM(4) .EQ. 0 ) THEN
C        ------   TRI DE ISOM(1) ISOM(2) ET ISOM(3)   ------
C         IA = ISOM(1)
C         IB = ISOM(2)
C         IC = ISOM(3)
         IF ( ISOM(1) .GT. ISOM(2) ) THEN
            IF ( ISOM(1) .GT. ISOM(3) ) THEN
               IF ( ISOM(2) .GT. ISOM(3) ) THEN
                  IA = ISOM(3)
                  IB = ISOM(2)
                  IC = ISOM(1)
               ELSE
                  IA = ISOM(2)
                  IB = ISOM(3)
                  IC = ISOM(1)
               END IF
            ELSE
               IA = ISOM(2)
               IB = ISOM(1)
               IC = ISOM(3)
            END IF
         ELSE
            IF ( ISOM(3) .GT. ISOM(2) ) THEN
               IA = ISOM(1)
               IB = ISOM(2)
               IC = ISOM(3)
            ELSE
               IF ( ISOM(1) .GT. ISOM(3) ) THEN
                  IA = ISOM(3)
                  IB = ISOM(1)
                  IC = ISOM(2)
               ELSE
                  IA = ISOM(1)
                  IB = ISOM(3)
                  IC = ISOM(2)
               END IF
            END IF
         END IF
         IS(1) = IA
         IS(2) = IB
         IS(3) = IC
         ISOM(4) = IS4
         DO 20 I=1,4
            ISOM(I) = ISAUV(I)
   20    CONTINUE
         RETURN
      ELSE
C        ------   TRI DE ISOM(1) ISOM(2) ISOM(3) ET ISOM(4)   ------
         DO 2 J=1,4
            IS(J) = ISOM(J)
    2    CONTINUE
         DO 3 J=1,4
            IP = ISOM(J)
            IOK = 0
            DO 4 K=1,4
               IF ( IP .GT. ISOM(K) ) IOK = IOK + 1
    4       CONTINUE
            IF ( IOK .EQ. 3 ) THEN
               IND = 1
               DO 5 K=1,4
                  IF ( K .NE. J ) THEN
                     ISOM(IND) = IS(K)
                     IND = IND + 1
                  END IF
    5          CONTINUE
               IS(4) = IP
               ISOM(4) = 0
               IS4     = IP
               GO TO 1
            END IF
    3    CONTINUE
         DO 30 I=1,4
            ISOM(I) = ISAUV(I)
   30    CONTINUE
      END IF
      END
