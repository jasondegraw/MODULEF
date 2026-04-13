      SUBROUTINE EC4NOD(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,SURFAC,
     +                  LSURFA,X,Y,NSIGMA,SIGMAE,DSIGMA)
C ********************************************************************
C   BUT: CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES-DEFORMATIONS
C   ~~~  DE L'ELEMENT DE LIAISON LINK4NOD
C
C    PARAMETRES D'ENTREE
C    ~~~~~~~~~~~~~~~~~~~
C   SURFAC(1): MODULE DE REACTION AU CISAILLEMENT:  ---->(KH)
C   SURFAC(2): MODULE DE REACTION A LA DILATANCE :  ---->(KV)
C   SURFAC(3): EPAISSEUR DE LA ZONE DE CONTACT   :  ---->(A )
C
C   PARAMETRES RESULTATS:
C   ~~~~~~~~~~~~~~~~~~~~
C   NSIGMA    : TABLEAU DESCRIPTIF DE SIGMAE ET DSIGMA .TYPE ENTIER.
C   SIGMAE    : COORDONNEES DES POINTS DE CALCUL .REEL.
C   DSIGMA    : MATRICE ELEMENTAIRE DES CONTRAINTES-DEFORMATIONS .RDP.
C ======================================================================
C   PROGRAMMEUR: N.TAKORABET  CEBTP/SES ST-REMY (PARIS) MAI/1987
C ======================================================================
      REAL X(*),Y(*)
      DIMENSION NSIGMA(10),SIGMAE(2)
      DOUBLE PRECISION DSIGMA(4,8),SURFAC(*),XX,YY,KH,KV,A,B,C,S,
     +                 C2,S2,CS,AL,EPS,P,Q
      COMMON/THELA0/I,INDICS,K,L,KH,KV,A,B,XX,YY,AL,EPS,C,S,C2,S2,CS,
     +               NWW(994)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST= 12 + 32*NBREMO
      NSTOC =-1
      NINDI = 1
      IF (NOCAL.EQ.2) GO TO 10
      LSURFA= 3*NBREMO
C
      RETURN
   10 CONTINUE
C
      IF(INDICS.NE.1) THEN
          XX = DBLE(X(3))-DBLE(X(1))
          YY = DBLE(Y(3))-DBLE(Y(1))
          AL = DSQRT(XX*XX+YY*YY)
          C  = XX/AL
          S  = YY/AL
          EPS= 1.D-03
          IF (DABS(C).LT.EPS) C = 0.D00
          IF (DABS(S).LT.EPS) S = 0.D00
          KH = SURFAC(1)
          KV = SURFAC(2)
      ENDIF
C
C   LE PREMIER TABLEAU
C   ~~~~~~~~~~~~~~~~~~
      NSIGMA(1) = 1
      NSIGMA(2) = 10
      NSIGMA(3) = 12
      NSIGMA(4) = 2
      NSIGMA(5) = 2
      NSIGMA(6) = 1
      NSIGMA(7) = NTYTA
      NSIGMA(8) = 4
      NSIGMA(9) = 8
      NSIGMA(10)= 0
C
C   CALCUL DU TABLEAU SIGMAE
C   ~~~~~~~~~~~~~~~~~~~~~~~~
      SIGMAE(1) = (X(1)+X(2))/2.D00
      SIGMAE(2) = (Y(1)+Y(2))/2.D00
C
C   CALCUL DU TABLEAU DSIGMA
C   ~~~~~~~~~~~~~~~~~~~~~~~~
      P=0.5
      Q=0.5
C
C ........CISAILLEMENT..........
      DSIGMA(1,1) =-C*P*KH
      DSIGMA(1,2) =-S*P*KH
      DSIGMA(1,3) =-C*Q*KH
      DSIGMA(1,4) =-S*Q*KH
      DSIGMA(1,5) = C*Q*KH
      DSIGMA(1,6) = S*Q*KH
      DSIGMA(1,7) = C*P*KH
      DSIGMA(1,8) = S*P*KH
C
C ........CONTRAINTE NORMALE......
      DSIGMA(2,1) = S*P*KV
      DSIGMA(2,2) =-C*P*KV
      DSIGMA(2,3) = S*Q*KV
      DSIGMA(2,4) =-C*Q*KV
      DSIGMA(2,5) =-S*Q*KV
      DSIGMA(2,6) = C*Q*KV
      DSIGMA(2,7) =-S*P*KV
      DSIGMA(2,8) = C*P*KV
C
C ........GLISSEMENT............
      DSIGMA(3,1) =-C*P
      DSIGMA(3,2) =-S*P
      DSIGMA(3,3) =-C*Q
      DSIGMA(3,4) =-S*Q
      DSIGMA(3,5) = C*Q
      DSIGMA(3,6) = S*Q
      DSIGMA(3,7) = C*P
      DSIGMA(3,8) = S*P
C
C ........DILATANCE...........
      DSIGMA(4,1) = S*P
      DSIGMA(4,2) =-C*P
      DSIGMA(4,3) = S*Q
      DSIGMA(4,4) =-C*Q
      DSIGMA(4,5) =-S*Q
      DSIGMA(4,6) = C*Q
      DSIGMA(4,7) =-S*P
      DSIGMA(4,8) = C*P
C
      END
