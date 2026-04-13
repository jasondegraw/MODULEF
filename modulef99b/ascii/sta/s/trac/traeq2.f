      SUBROUTINE TRAEQ2(NEQUI,VALEUR,B4,XX,YY,ITRAIT,IMARQ,NUM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : TRACER DES EQUIPOTENTIELLES SUR UN TRIANGLE P1
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  XX,YY    : COORDONNEES DES 3 SOMMETS
C  B4       : SOLUTION EN CES 3 SOMMETS
C  NEQUI    : NOMBRE TOTAL D EQUIPOTENTIELLES
C  VALEUR   : VALEUR DES EQUIPOTENTIELLES
C  NUM      : 0 ISOVALEURS NON MARQUEES , 1 SINON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA  1987
C  ...................................................................
      DIMENSION VALEUR(NEQUI),B4(3),XPO1(2),XPO2(2),XX(3),YY(3),IMARQ(*)
      CHARACTER*4 MARQUE,BUF
  100 FORMAT('(I',I1,')')
C
      DO 20 IK=1,NEQUI
         VAL  = VALEUR(IK)
         D1   = VAL - B4(1)
         DIF1 = ABS( D1 )
         D2   = VAL - B4(2)
         DIF2 = ABS( D2 )
         D3   = VAL - B4(3)
         DIF3 = ABS( D3 )
         IF ( DIF1 + DIF2 + DIF3 ) 20,20,1
    1    IF ( DIF1 + DIF2 ) 2,2,3
    2    X1 = XX(1)
         Y1 = YY(1)
         X2 = XX(2)
         Y2 = YY(2)
         GO TO 17
    3    IF ( DIF1 + DIF3 ) 4,4,5
    4    X1 = XX(1)
         Y1 = YY(1)
         X2 = XX(3)
         Y2 = YY(3)
         GO TO 17
    5    IF ( DIF2 + DIF3 ) 6,6,7
    6    X1 = XX(2)
         Y1 = YY(2)
         X2 = XX(3)
         Y2 = YY(3)
         GO TO 17
    7    CONTINUE
         IF ( D1*D2 ) 8,8,14
    8    A4 = DIF1 + DIF2
         X1 = ( DIF2*XX(1) + DIF1*XX(2) )/A4
         Y1 = ( DIF2*YY(1) + DIF1*YY(2) )/A4
         X2 = X1
         Y2 = Y1
         IF ( D3 ) 10,9,10
    9    X2 = XX(3)
         Y2 = YY(3)
         GO TO 17
   10    IF ( D1*D3 ) 11,12,12
   11    A4 = DIF1 + DIF3
         X2 = ( DIF3*XX(1) + DIF1*XX(3) )/A4
         Y2 = ( DIF3*YY(1) + DIF1*YY(3) )/A4
         GO TO 17
   12    IF ( D2*D3 ) 13,17,17
   13    A4 = DIF2 + DIF3
         X2 = ( DIF3*XX(2) + DIF2*XX(3) )/A4
         Y2 = ( DIF3*YY(2) + DIF2*YY(3) )/A4
         GO TO 17
   14    IF ( D1*D3 ) 16,15,20
   15    X1 = XX(3)
         Y1 = YY(3)
         X2 = X1
         Y2 = Y1
         GO TO 17
   16    A4 = DIF1 + DIF3
         X1 = ( DIF3*XX(1) + DIF1*XX(3) )/A4
         Y1 = ( DIF3*YY(1) + DIF1*YY(3) )/A4
         A4 = DIF2 + DIF3
         X2 = ( DIF3*XX(2) + DIF2*XX(3) )/A4
         Y2 = ( DIF3*YY(2) + DIF2*YY(3) )/A4
   17    CONTINUE
         XPO1(1) = X1
         XPO1(2) = X2
         XPO2(1) = Y1
         XPO2(2) = Y2
C        ---   TRAIT :
         IF ( IK .EQ. 1 ) THEN
            CALL THICK(0.5)
         ELSE IF ( IK .EQ. NEQUI ) THEN
            CALL THICK(0.7)
         ELSE
            CALL THICK(0.01)
         END IF
C        ---   TRACE :
         NBRE = 2
         CALL DRAW3(ITRAIT)
         IF ( NUM .EQ. 0 )THEN
            CALL POLY2(XPO1,XPO2,NBRE)
            GO TO 20
         ENDIF
C        ---   MARQUAGE :
         LONG = 15
         NSTEP = MAX( NEQUI / 19 , 1 )
         IF ( MOD( IK, NSTEP ) .NE. 0 .AND. IK .NE. 1 )THEN
            CALL POLY2(XPO1,XPO2,NBRE)
            GO TO 20
         ENDIF
         IF ( IMARQ(IK) .EQ. LONG .OR. IMARQ(IK) .EQ. 0 ) THEN
            CALL INQMSQ(XMIN,XMAX,YMIN,YMAX)
            XMAR = 0.5 * ( X1 + X2 )
            YMAR = 0.5 * ( Y1 + Y2 )
            IF ( XMAR .LT. XMIN  .OR.  XMAR .GT. XMAX )THEN
               CALL POLY2(XPO1,XPO2,NBRE)
               GO TO 20
            ENDIF
            IF ( YMAR .LT. YMIN  .OR.  YMAR .GT. YMAX )THEN
               CALL POLY2(XPO1,XPO2,NBRE)
               GO TO 20
            ENDIF
            IMARQ(IK) = 1
            MARQUE = '   '
            WRITE ( BUF,100 ) INT( LOG10( FLOAT(IK) + .0001 ) ) + 1
            WRITE ( MARQUE, BUF ) IK
            N=LONGG(MARQUE)
            CALL CTRTXT(0.5,0.5)
            CALL TXT2D(MARQUE,N,XMAR,YMAR)
         ELSE
            IMARQ(IK) = IMARQ(IK) + 1
            CALL POLY2(XPO1,XPO2,NBRE)
         END IF
   20 CONTINUE
      END
