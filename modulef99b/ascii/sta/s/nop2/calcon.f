      SUBROUTINE CALCON(NB,X1,X2,X3,PT,NUMERO,IS1,IS2,IS3,
     +                  INDIC,BETA,POIDS)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : GENERER LES POINTS SUR UNE FACE TRIANGULAIRE A PARTIR
C     ---   DE SON CONTOUR  ( I.E. REMPLIR PT A PARTIR DE NUMERO )
C         1-------> NB
C          1          1
C           |         |      ( A PARTIR DE CORFA3, VERSION SIMPLIFIEE)
C            |        |
C             |       |
C              |      |
C               V     V
C                NB  NB
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEURS : PL. G  E.S  INRIA 1988
C     .................................................................
      INTEGER NB
      REAL X1(2,NB),X2(2,NB),X3(2,NB)
      REAL PT(2,*),POIDS(*)
C
      REAL XA,YA,XB,YB,XC,YC,XD,YD, XBA,YBA,XDC,YDC,XCA,YCA,DET,UP,T
      INTEGER I,J,IP,NUMERO
C
      CALL TRISUR(PT(1,IS1),PT(1,IS2),PT(1,IS3),SOMME)
C
      IP = NUMERO
      DO 100 J=1,NB
         XA = X1(1,J)
         YA = X1(2,J)
         XB = X2(1,J)
         YB = X2(2,J)
         XBA = XB - XA
         YBA = YB - YA
         DO 101 I=1,NB-J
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
     +                + D3*POIDS(IS3)
            POIDS(IP) = POIDS(IP) / SOMME
            IF ( INDIC .NE. 0 ) THEN
               IPUIS = MAX(MIN(I-1,NB-I),MIN(J-1,NB-J))
               IPUIS = MIN(IPUIS,10)
               COEF  = BETA**IPUIS
               POIDS(IP) = COEF * POIDS(IP)
            END IF
            IP = IP + 1
101      CONTINUE
100   CONTINUE
      NUMERO = IP
      RETURN
      END
