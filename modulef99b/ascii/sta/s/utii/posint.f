      SUBROUTINE POSINT(XX,YY,NDIM,NCGE,COOR,ITEST)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : VOIR SI LE POINT XX YY EST DANS L'ELEMENT DONNE ( ITEST = 1 )
C  ---   ( ELEMENT EN PROJECTION DANS LE PLAN X,Y )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION COOR(NDIM,*)
      INTEGER NEXT3(3)
      DATA NEXT3 / 2 , 3 , 1 /
C
      ITEST = 1
      ICOMPT = 0
      ZERO = 0.
      IF ( NCGE .EQ. 3 ) THEN
C        ---   UN TRIANGLE :
         DO 1 I=1,3
            I1 = NEXT3(I)
            V11 = COOR(1,I1) - COOR(1,I)
            V21 = COOR(2,I1) - COOR(2,I)
            V12 = XX - COOR(1,I)
            V22 = YY - COOR(2,I)
            PV  = V11 * V22 - V12 * V21
            IF ( PV .LT. 0. ) THEN
               ZERO = ZERO - PV
               ICOMPT = ICOMPT - 1
            ELSE
               ZERO = ZERO + PV
               ICOMPT = ICOMPT + 1
            ENDIF
    1    CONTINUE
         IF ( ABS(ICOMPT) .EQ. 3 .AND. ZERO .NE. 0 ) THEN
            RETURN
         ELSE
            ITEST = 0
            RETURN
         ENDIF
      ELSE IF ( NCGE .EQ. 4 ) THEN
C        ---   UN QUADRANGLE :
         DO 2 I=1,3
            I1 = NEXT3(I)
            V11 = COOR(1,I1) - COOR(1,I)
            V21 = COOR(2,I1) - COOR(2,I)
            V12 = XX - COOR(1,I)
            V22 = YY - COOR(2,I)
            PV  = V11 * V22 - V12 * V21
            IF ( PV .LT. 0. ) THEN
               ZERO = ZERO - PV
               ICOMPT = ICOMPT - 1
            ELSE
               ZERO = ZERO + PV
               ICOMPT = ICOMPT + 1
            END IF
    2    CONTINUE
         IF ( ABS(ICOMPT) .EQ. 3 .AND. ZERO .NE. 0 ) THEN
            RETURN
         ELSE
            ZERO = 0
            ICOMPT = 0
         ENDIF
         DO 3 I=3,5
            I0 = I
            IF ( I0 .EQ. 5 ) I0 = 1
            I1 = I + 1
            IF ( I1 .EQ. 5 ) I1 = 1 
            IF ( I1 .EQ. 6 ) I1 = 3
            V11 = COOR(1,I1) - COOR(1,I0)
            V21 = COOR(2,I1) - COOR(2,I0)
            V12 = XX - COOR(1,I0)
            V22 = YY - COOR(2,I0)
            PV  = V11 * V22 - V12 * V21
            IF ( PV .LT. 0. ) THEN
               ZERO = ZERO - PV
               ICOMPT = ICOMPT - 1
            ELSE
               ZERO = ZERO + PV
               ICOMPT = ICOMPT + 1
            END IF
    3    CONTINUE
         IF ( ABS(ICOMPT) .EQ. 3 .AND. ZERO .NE. 0 ) THEN
            RETURN
         ELSE
            ITEST = 0
            RETURN
         ENDIF
      ELSE
C        ---   ERREUR :
         CALL ARRET(1)
      END IF
      END
