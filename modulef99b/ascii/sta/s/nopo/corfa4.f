      SUBROUTINE CORFA4(NB1,NB2,X1,X2,X3,X4,XYZG,NUMERO)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : GENERER LES POINTS SUR UNE FACE QUADRANGULAIRE A PARTIR
C     ---   DE SON CONTOUR  ( I.E. REMPLIR XYZG A PARTIR DE NUMERO )
C           1------->N1
C        1              1
C        |              |
C        |              |
C        |              |
C        |              |
C        V              V
C        N4 1------->N3 N2     ( N3 = N1 , N4 = N2 )
C     REMARQUE :
C     --------
C     METTRE EN SOMMET 1 ( X1(1,1).. ) LE SOMMET D'INDICE LE PLUS PETIT
C     ENSUITE ( X1(1,NB1).. ) SON SUIVANT DIFFERENT DE CELUI D'INDICE
C     LE PLUS GRAND , PUIS SUIVRE L'ORDRE DU DESSIN CI-DESSUS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEURS : PL. G  E.S  INRIA 1988
C     .................................................................
      PARAMETER ( MXNODE = 102 )
      INTEGER NB1,NB2
      REAL X1(3,NB1),A1(2),B1(2),A2(2),B2(2)
      REAL X2(3,NB2)
      REAL X3(3,NB1)
      REAL X4(3,NB2)
      REAL XYZG(3,*)
C
      REAL L1,L2,L3,L4,W,FF1(3),FF2(3),FF3(3),FF4(3),XC,YC
      REAL XX,YY,ZZ
      INTEGER I,J,IP
      REAL F1(MXNODE),F2(MXNODE),F3(MXNODE),F4(MXNODE)
C
      L1 = 0.
      DO 1 I=1,NB1-1
         L1 = L1 + SQRT( (X1(1,I+1)-X1(1,I))**2 + (X1(2,I+1)-X1(2,I))**2
     +                 + (X1(3,I+1)-X1(3,I))**2 )
1     CONTINUE
      L2 = 0.
      DO 2 I=1,NB2-1
         L2 = L2 + SQRT( (X2(1,I+1)-X2(1,I))**2 + (X2(2,I+1)-X2(2,I))**2
     +                 + (X2(3,I+1)-X2(3,I))**2 )
2     CONTINUE
      L3 = 0.
      DO 3 I=1,NB1-1
         L3 = L3 + SQRT( (X3(1,I+1)-X3(1,I))**2 + (X3(2,I+1)-X3(2,I))**2
     +                 + (X3(3,I+1)-X3(3,I))**2 )
3     CONTINUE
      L4 = 0.
      DO 4 I=1,NB2-1
         L4 = L4 + SQRT( (X4(1,I+1)-X4(1,I))**2 + (X4(2,I+1)-X4(2,I))**2
     +                 + (X4(3,I+1)-X4(3,I))**2 )
4     CONTINUE
      W     = 0.
      F1(1) = 0.
      DO 10 I=1,NB1-1
         W = W + SQRT( (X1(1,I+1)-X1(1,I))**2 + (X1(2,I+1)-X1(2,I))**2
     +               + (X1(3,I+1)-X1(3,I))**2 )
         F1(I+1) = W / L1
10    CONTINUE
      W     = 0.
      F2(1) = 0.
      DO 20 I=1,NB2-1
         W =W + SQRT( (X2(1,I+1)-X2(1,I))**2 + (X2(2,I+1)-X2(2,I))**2
     +              + (X2(3,I+1)-X2(3,I))**2 )
         F2(I+1) = W / L2
20    CONTINUE
      W     = 0.
      F3(1) = 0.
      DO 30 I=1,NB1-1
         W = W + SQRT( (X3(1,I+1)-X3(1,I))**2 + (X3(2,I+1)-X3(2,I))**2
     +               + (X3(3,I+1)-X3(3,I))**2 )
         F3(I+1) = W / L3
30    CONTINUE
      W     = 0.
      F4(1) = 0.
      DO 40 I=1,NB2-1
         W = W + SQRT( (X4(1,I+1)-X4(1,I))**2 + (X4(2,I+1)-X4(2,I))**2
     +               + (X4(3,I+1)-X4(3,I))**2 )
         F4(I+1) = W / L4
40    CONTINUE
C
      IP = NUMERO
      DO 100 I=2,NB2-1
C        CALCUL DE XC ET YC :
         A2(1) = 1.
         A2(2) = F2(I)
         B2(1) = 0.
         B2(2) = F4(I)
         CALL CORDRO(A2(1),A2(2),B2(1),B2(2),ALPHA2,BETA2,GAMMA2)
         DO 101 J=2,NB1-1
C           CALCUL DE XC ET YC (SUITE) :
            A1(1) = F1(J)
            A1(2) = 0.
            B1(1) = F3(J)
            B1(2) = 1.
            CALL CORDRO(A1(1),A1(2),B1(1),B1(2),ALPHA1,BETA1,GAMMA1)
C
            DET1 = ALPHA1 * BETA2 - ALPHA2 * BETA1
            XC = ( - GAMMA1 * BETA2  + GAMMA2 * BETA1  ) / DET1
            YC = ( - GAMMA2 * ALPHA1 + GAMMA1 * ALPHA2 ) / DET1
C
            YM1 = 1. - YC
            XM1 = 1. - XC
            INT = 0
            DO 41 K=1,NB1-1
               IF ( XC .GE. F1(K)  .AND. XC .LT. F1(K+1) ) THEN
                  INT = K
               END IF
   41       CONTINUE
            IF ( INT .NE. 0 ) THEN
               DIFF1 = XC - F1(INT)
               DIFF2 = F1(INT+1) - XC
            ELSE
               CALL TILT
            END IF
            ALPHA = DIFF1 / ( DIFF1 + DIFF2 )
            DO 42 K=1,3
               FF1(K) = (1. - ALPHA) * X1(K,INT) + ALPHA * X1(K,INT+1)
   42       CONTINUE
C
            INT = 0
            DO 51 K=1,NB1-1
               IF ( XC .GE. F3(K)  .AND. XC .LT. F3(K+1) ) THEN
                  INT = K
               END IF
   51       CONTINUE
            IF ( INT .NE. 0 ) THEN
               DIFF1 = XC- F3(INT)
               DIFF2 = F3(INT+1) - XC
            ELSE
               CALL TILT
            END IF
            ALPHA = DIFF1 / ( DIFF1 + DIFF2 )
            DO 52 K=1,3
               FF3(K) = (1. - ALPHA) * X3(K,INT) + ALPHA * X3(K,INT+1)
   52       CONTINUE
C
            INT = 0
            DO 61 K=1,NB2-1
               IF ( YC .GE. F2(K)  .AND. YC .LT. F2(K+1) ) THEN
                  INT = K
               END IF
   61       CONTINUE
            IF ( INT .NE. 0 ) THEN
               DIFF1 = YC - F2(INT)
               DIFF2 = F2(INT+1) - YC
            ELSE
               CALL TILT
            END IF
            ALPHA = DIFF1 / ( DIFF1 + DIFF2 )
            DO 62 K=1,3
               FF2(K) = (1. - ALPHA) * X2(K,INT) + ALPHA * X2(K,INT+1)
   62       CONTINUE
C
            INT = 0
            DO 71 K=1,NB2-1
               IF ( YC .GE. F4(K)  .AND. YC .LT. F4(K+1) ) THEN
                  INT = K
               END IF
   71       CONTINUE
            IF ( INT .NE. 0 ) THEN
               DIFF1 = YC - F4(INT)
               DIFF2 = F4(INT+1) - YC
            ELSE
               CALL TILT
            END IF
            ALPHA = DIFF1 / ( DIFF1 + DIFF2 )
            DO 72 K=1,3
               FF4(K) = (1. - ALPHA) * X4(K,INT) + ALPHA * X4(K,INT+1)
   72       CONTINUE
C
            DO 70 K=1,3
            XX  = YM1*FF1(K) + XC*FF2(K) + YC*FF3(K) + XM1*FF4(K)
     +          - ( XM1*YM1*X4(K,1) + XC*YM1*X1(K,NB1)
     +          +   XC*YC*X2(K,NB2) + XM1*YC*X3(K,1)   )
C           ------   REMPLIR XYZG POUR LES POINTS IP,IP+1.. ------
            XYZG(K,IP) = XX
   70       CONTINUE
            IP = IP + 1
101      CONTINUE
100   CONTINUE
      RETURN
      END
