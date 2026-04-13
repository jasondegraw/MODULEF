      SUBROUTINE GEOMET(X,PT,IEX1,IEX2,H0I,HNI,NB,IS,COTE,C,
     +                  INDIC,BETA,POIDS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PROGRESSION GEOM SUR UNE DROITE ENTRE 2 POINTS
C  ---   CREATION DU PREMIER NUAGE DE POINTS INTERNES.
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
      RAISON = ( C + HN ) /  ( C + H0 )
      RAI1   = 1. - RAISON
      N1 = NB + 1
      IF ( ABS( RAI1 ) .LE. 1.E-03 ) THEN
         IR = 1
C         RAISON = 1.
         H0 =  C /  N1
         HN = H0
      ELSE
         IR = 0
         H0 = RAI1 * C / ( ( 1. -RAISON**N1)*RAISON)
         HN = RAI1 * C * RAISON**N1 / ( 1. -RAISON**N1 )
      END IF
      RAISON = ( C + HN ) /  ( C + H0 )
      IF ( ABS( RAISON - 1. ) .LE. 1.E-03 ) THEN
         IR = 1
      END IF
      C1 = IS * COTE(1)
      C2 = IS * COTE(2)
      DO 1 I=1,NB
         IF ( IR .EQ. 1 ) THEN
            DI = FLOAT(I) / FLOAT(N1)
         ELSE
            DI = ( 1 - RAISON**I ) / (1 - RAISON**N1 )
         END IF
         X(1,I) = X1 + DI * C1
         X(2,I) = Y1 + DI * C2
         POIDS(I) =  H0I * ( 1. - DI) + DI * HNI
         IF ( INDIC .NE. 0 ) THEN
            IPUIS = MIN(I,NB+1-I) - 1
            IPUIS = MIN(IPUIS,10)
            COEF  = BETA**IPUIS
            POIDS(I) = COEF * POIDS(I)
         END IF
    1 CONTINUE
      END
