      SUBROUTINE ARITHM(X,PT,IEX1,IEX2,H0I,HNI,NB,IS,COTE,C,
     +                  INDIC,BETA,POIDS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PROGRESSION ARITH SUR UNE DROITE ENTRE 2 POINTS
C  ---   POINTS INTERNES .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. G. INRIA 1991
C  ...................................................................
      REAL PT(2,*),X(2,*),POIDS(*),COTE(2)
C
      IF ( NB .EQ. 0 ) RETURN
C
      X1 = PT(1,IEX1)
      Y1 = PT(2,IEX1)
      H0 = H0I
      HN = HNI
      N1 = NB + 1
      N1N2 = N1 * (NB+2)
      IF ( C .GE. H0 + HN ) THEN
         RAISON = 2. *  C * ( HN - H0 )  / (N1N2*(HN+H0))
         H0 = ( 2.*C - N1N2*RAISON ) / ( 2.*N1 )
C         HN = ( 2.*C + N1N2*RAISON ) / ( 2.*N1 )
      ELSE
        ALPHA = 2 * C / ( N1 * ( H0 + HN)  )
        H0 = ALPHA * H0
C        HN = ALPHA * HN
      END IF
      RAISON = 2. * (  C - N1*H0 ) / N1N2
C
      C1 = IS * COTE(1)  / C
      C2 = IS * COTE(2)  / C
      DO 1 I=1,NB
         DI =  RAISON * I * (I+1) / 2. + I*H0
         X(1,I) = X1 + DI * C1
         X(2,I) = Y1 + DI * C2
         DI = DI / C
         POIDS(I) =  H0I * ( 1. - DI) + DI * HNI
         IF ( INDIC .NE. 0 ) THEN
            IPUIS = MIN(I,NB+1-I) - 1
            IPUIS = MIN(IPUIS,10)
            COEF  = BETA**IPUIS
            POIDS(I) = COEF * POIDS(I)
         END IF
    1 CONTINUE
      END
