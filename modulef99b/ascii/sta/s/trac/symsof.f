      SUBROUTINE SYMSOF(NUMERO,X,Y,DX,DY,ILEG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER DES SYMBOLE EN SOFT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION XX(41),YY(41)
C
      IF ( ILEG .EQ. 0 ) THEN
         RAPX = 150.
         RAPY = 150.
      ELSE
         RAPX = 125.
         RAPY = 125.
      END IF
      HX = DX / RAPX
      HY = DY / RAPY
      IF ( NUMERO .EQ. 1  .OR.  NUMERO .EQ. 3 ) THEN
         NBRE = 2
         XX(1) = X
         XX(2) = X
         YY(1) = Y - HY
         YY(2) = Y + HY
         CALL POLY2(XX,YY,NBRE)
         XX(1) = X - HX
         XX(2) = X + HX
         YY(1) = Y
         YY(2) = Y
         CALL POLY2(XX,YY,NBRE)
      END IF
      IF ( NUMERO .EQ. 2  .OR.  NUMERO .EQ. 3 ) THEN
         HX = .7 * HX
         HY = .7 * HY
         NBRE = 2
         XX(1) = X - HX
         XX(2) = X + HX
         YY(1) = Y - HY
         YY(2) = Y + HY
         CALL POLY2(XX,YY,NBRE)
         XX(1) = X - HX
         XX(2) = X + HX
         YY(1) = Y + HY
         YY(2) = Y - HY
         CALL POLY2(XX,YY,NBRE)
      END IF
      IF ( NUMERO .EQ. 4 ) THEN
         HX = .8 * HX
         HY = .8 * HY
         NBRE = 5
         XX(1) = X - HX
         XX(2) = X + HX
         XX(3) = X + HX
         XX(4) = X - HX
         XX(5) = XX(1)
         YY(1) = Y - HY
         YY(2) = Y - HY
         YY(3) = Y + HY
         YY(4) = Y + HY
         YY(5) = YY(1)
         CALL POLY2(XX,YY,NBRE)
      END IF
      IF ( NUMERO .EQ. 5 ) THEN
         NBRE = 5
         XX(1) = X
         XX(2) = X + HX
         XX(3) = X
         XX(4) = X - HX
         XX(5) = XX(1)
         YY(1) = Y - HY
         YY(2) = Y
         YY(3) = Y + HY
         YY(4) = Y
         YY(5) = YY(1)
         CALL POLY2(XX,YY,NBRE)
      END IF
      IF ( NUMERO .EQ. 6  .OR.  NUMERO .EQ. 8 ) THEN
         IF ( NUMERO .EQ. 8 ) THEN
            HX = .8 * HX
            HY = .8 * HY
         END IF
         NBRE = 4
         XX(1) = X - HX
         XX(2) = X + HX
         XX(3) = X
         XX(4) = XX(1)
         YY(1) = Y - HY
         YY(2) = Y - HY
         YY(3) = Y + HY
         YY(4) = YY(1)
         CALL POLY2(XX,YY,NBRE)
      END IF
      IF ( NUMERO .EQ. 7  .OR.  NUMERO .EQ. 8 ) THEN
         IF ( NUMERO .EQ. 8 ) THEN
            HX = .8 * HX
            HY = .8 * HY
         END IF
         NBRE = 4
         XX(1) = X
         XX(2) = X + HX
         XX(3) = X - HX
         XX(4) = XX(1)
         YY(1) = Y - HY
         YY(2) = Y + HY
         YY(3) = Y + HY
         YY(4) = YY(1)
         CALL POLY2(XX,YY,NBRE)
      END IF
      IF ( NUMERO .EQ. 9 ) THEN
         XPI  = 3.14159
         NBRE = 31
         DELTA = 2. * XPI / FLOAT( NBRE )
         ANG  = 0.
         DO 1 J=1,NBRE
            XX(J) = X + HX * COS( ANG )
            YY(J) = Y + HY * SIN( ANG )
            ANG = ANG + DELTA
    1    CONTINUE
         CALL POLY2(XX,YY,NBRE)
         NBRE = 2
         XX(2) = XX(NBRE)
         XX(3) = XX(1)
         YY(2) = YY(NBRE)
         YY(3) = YY(1)
         CALL POLY2(XX(2),YY(2),NBRE)
      END IF
      IF ( NUMERO .EQ. 10 ) THEN
         NBRE = 5
         XX(1) = X
         XX(2) = X + HX
         XX(3) = X - HX
         XX(4) = X
         XX(5) = XX(1)
         YY(1) = Y - HY
         YY(2) = Y
         YY(3) = Y
         YY(4) = Y + HY
         YY(5) = YY(1)
         CALL POLY2(XX,YY,NBRE)
      END IF
      IF ( NUMERO .EQ. 11 ) THEN
         NBRE = 2
         XX(1) = X
         XX(2) = X
         YY(1) = Y - HY
         YY(2) = Y + HY
         CALL POLY2(XX(1),YY(1),NBRE)
         XX(3) = X - HX /4
         XX(4) = XX(3)
         YY(3) = Y - HY/2
         YY(4) = Y + HY/2
         CALL POLY2(XX(3),YY(3),NBRE)
         XX(5) = X - HX /2
         XX(6) = XX(5)
         YY(5) = Y + HY/8
         YY(6) = Y - HY/8
         CALL POLY2(XX(5),YY(5),NBRE)
         XX(7) = X + HX /4
         XX(8) = XX(7)
         YY(7) = YY(3)
         YY(8) = YY(4)
         CALL POLY2(XX(7),YY(7),NBRE)
         XX(9) = X + HX /2
         XX(10) = XX(9)
         YY(9) = YY(5)
         YY(10) = YY(6)
         CALL POLY2(XX(9),YY(9),NBRE)
      ENDIF
      END
