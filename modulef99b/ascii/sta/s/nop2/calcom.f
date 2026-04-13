      SUBROUTINE CALCOM(NB,NB3,X1,X2,X3,ICO3,Z1,Z2,Z3,PT,NUMERO,
     +                  IS1,IS2,IS3,INDIC,BETA,POIDS)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : GENERER LES POINTS SUR UNE FACE TRIANGULAIRE A PARTIR
C     ---   DE SON CONTOUR  ( I.E. REMPLIR XYZG A PARTIR DE NUMERO )
C         1-------> NB
C          1          1
C           |         | ( A PARTIR DE CALCON AVEC 2 PARAMETRES)
C            |        | ( NB3 COTE X3 (RANG ICO3) SUPPOSE PLUS PETIT)
C             |       |
C              |      |
C               V     V
C               NB3  NB
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEURS : PL. G  E.S  INRIA 1988
C     .................................................................
      INTEGER NB,NB3
      REAL X1(2,*),X2(2,*),X3(2,*),Z1(2),Z2(2),Z3(2)
      REAL PT(2,*),POIDS(*)
C
      REAL XA,YA,XB,YB,XC,YC,XD,YD, XBA,YBA,XDC,YDC,XCA,YCA,DET,UP,T
      INTEGER I,J,IP,NUMERO
C
      IF ( NB3 .EQ. 2 ) RETURN
C
      CALL TRISUR(PT(1,IS1),PT(1,IS2),PT(1,IS3),SOMME)
C
      IP = NUMERO
      IF ( ICO3 .EQ. 1 ) THEN
         XA = Z1(1)
         YA = Z1(2)
         DO 100 J=1,NB3
            XB = X1(1,J)
            YB = X1(2,J)
            XBA = XB - XA
            YBA = YB - YA
            DO 101 I=1,NB
               XC = X3(1,I)
               YC = X3(2,I)
               XD = X2(1,I)
               YD = X2(2,I)
               XDC = XD - XC
               YDC = YD - YC
C
               XCA = XC - XA
               YCA = YC - YA
               DET = XBA * YDC - YBA * XDC
               UP  = XCA * YDC - YCA * XDC
               T   = UP / DET
C
               PT(1,IP) = XA + T * XBA
               PT(2,IP) = YA + T * YBA
               CALL TRISUR(PT(1,IS1),PT(1,IP) ,PT(1,IS3),D2)
               CALL TRISUR(PT(1,IS1),PT(1,IS2),PT(1,IP), D3)
               D1 = SOMME - D2 - D3
               POIDS(IP) = D1*POIDS(IS1) + D2*POIDS(IS2)
     +                   + D3*POIDS(IS3)
               POIDS(IP) = POIDS(IP) / SOMME
               IF ( INDIC .NE. 0 ) THEN
                  IPUIS = MAX(MIN(I-1,NB-I),MIN(J-1,NB3-J))
                  IPUIS = MIN(IPUIS,10)
                  COEF  = BETA**IPUIS
                  POIDS(IP) = COEF * POIDS(IP)
               END IF
               IP = IP + 1
101         CONTINUE
100      CONTINUE
      ELSE IF ( ICO3 .EQ. 2 ) THEN
         XA = Z2(1)
         YA = Z2(2)
         DO 200 J=1,NB3
            XB = X2(1,J)
            YB = X2(2,J)
            XBA = XB - XA
            YBA = YB - YA
            DO 201 I=1,NB
               XC = X3(1,I)
               YC = X3(2,I)
               XD = X1(1,NB+1-I)
               YD = X1(2,NB+1-I)
               XDC = XD - XC
               YDC = YD - YC
C
               XCA = XC - XA
               YCA = YC - YA
               DET = XBA * YDC - YBA * XDC
               UP  = XCA * YDC - YCA * XDC
               T   = UP / DET
C
               PT(1,IP) = XA + T * XBA
               PT(2,IP) = YA + T * YBA
               CALL TRISUR(PT(1,IS1),PT(1,IP) ,PT(1,IS3),D2)
               CALL TRISUR(PT(1,IS1),PT(1,IS2),PT(1,IP), D3)
               D1 = SOMME - D2 - D3
               POIDS(IP) = D1*POIDS(IS1) + D2*POIDS(IS2)
     +                   + D3*POIDS(IS3)
               POIDS(IP) = POIDS(IP) / SOMME
               IF ( INDIC .NE. 0 ) THEN
                  IPUIS = MAX(MIN(I-1,NB-I),MIN(J-1,NB3-J))
                  IPUIS = MIN(IPUIS,10)
                  COEF  = BETA**IPUIS
                  POIDS(IP) = COEF * POIDS(IP)
               END IF
               IP = IP + 1
201         CONTINUE
200      CONTINUE
      ELSE
         XD = Z3(1)
         YD = Z3(2)
         DO 300 J=1,NB
            XA = X2(1,J)
            YA = X2(2,J)
            XB = X1(1,J)
            YB = X1(2,J)
            XBA = XB - XA
            YBA = YB - YA
            DO 301 I=1,NB3
               XC = X3(1,I)
               YC = X3(2,I)
               XDC = XD - XC
               YDC = YD - YC
C
               XCA = XC - XA
               YCA = YC - YA
               DET = XBA * YDC - YBA * XDC
               UP  = XCA * YDC - YCA * XDC
               T   = UP / DET
C
               PT(1,IP) = XA + T * XBA
               PT(2,IP) = YA + T * YBA
               CALL TRISUR(PT(1,IS1),PT(1,IP) ,PT(1,IS3),D2)
               CALL TRISUR(PT(1,IS1),PT(1,IS2),PT(1,IP), D3)
               D1 = SOMME - D2 - D3
               POIDS(IP) = D1*POIDS(IS1) + D2*POIDS(IS2)
     +                   + D3*POIDS(IS3)
               POIDS(IP) = POIDS(IP) / SOMME
               IF ( INDIC .NE. 0 ) THEN
                  IPUIS = MAX(MIN(I-1,NB3-I),MIN(J-1,NB-J))
                  IPUIS = MIN(IPUIS,10)
                  COEF  = BETA**IPUIS
                  POIDS(IP) = COEF * POIDS(IP)
               END IF
               IP = IP + 1
301         CONTINUE
300      CONTINUE
      END IF
      NUMERO = IP
      RETURN
      END
