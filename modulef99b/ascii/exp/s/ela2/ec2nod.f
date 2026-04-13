      SUBROUTINE EC2NOD(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +           SURFAC,LSURFA,X,Y,NSIGMA,SIGMAE,DSIGMA)
C **********************************************************************
C   BUT: CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C   ~~~  DEFORMATINS DE L'ELEMENT LINK2NOD
C
C   PARAMETRS D'ENTREE :     
C   ~~~~~~~~~~~~~~~~~~
C   SURFAC(1): MODULE DE REACTION AU CISAILLEMENT---->(KH)
C   SURFAC(2): MODULE DE REACTION A LA DILATANCE----->(KV)
C   SURFAC(4): ORIENTATION DE L'ELEMENT PAR RAPPORT AU REP. GLOBAL(TETA)
C
C   PARAMETRES RESULTATS :
C   ~~~~~~~~~~~~~~~~~~~~
C   NSIGMA    : TABLEAU DESCRIPTIF DE SIGMAE ET DSIGMA .TYPE ENTIER.
C   SIGMAE    : COORDONNEES DES POINTS DE CALCUL .REEL.
C   DSIGMA    : MATRICE ELEMENTAIRE DES CONTRAINTES-DEFORMATIONS .RDP.
C ======================================================================
C   PROGRAMMEUR: N.TAKORABET  CEBTP/SES ST-REMY (PARIS) DEC/1986
C ======================================================================
C
      REAL X(1),Y(1)
      DIMENSION NSIGMA(10),SIGMAE(2)
      DOUBLE PRECISION DSIGMA(4,4),SURFAC(4),S,C,KV,KH,A,TETA
      COMMON/THELA0/I,INDICS,K,L,KH,KV,A,TETA,S,C,C2,S2,SC,NWW(1005)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST= 12 + 16*NBREMO
      NSTOC =-1
      NINDI = 1
      IF (NOCAL.EQ.2) GO TO 10
      LSURFA= 4*NBREMO
C
      RETURN
   10 CONTINUE
C
      IF(INDICS.NE.1) THEN
          KH   = SURFAC(1)
          KV   = SURFAC(2)
          TETA = SURFAC(4)*(3.1415927/180.)
          S    = DSIN(TETA)
          C    = DCOS(TETA)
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
      NSIGMA(9) = 4
      NSIGMA(10)= 0
C
C   CALCUL DU TABLEAU SIGMAE
C   ~~~~~~~~~~~~~~~~~~~~~~~~
      SIGMAE(1) = X(1)
      SIGMAE(2) = Y(1)
C
C   CALCUL DU TABLEAU DSIGMA
C   ~~~~~~~~~~~~~~~~~~~~~~~~
C ......CISAILLEMENT.......
      DSIGMA(1,1) =-C*KH
      DSIGMA(1,2) =-S*KH
      DSIGMA(1,3) = C*KH
      DSIGMA(1,4) = S*KH
C
C ......CONTRAINTE NORMALE..
      DSIGMA(2,1) = S*KV
      DSIGMA(2,2) =-C*KV
      DSIGMA(2,3) =-S*KV
      DSIGMA(2,4) = C*KV
C
C ......GLISSEMENT.........
      DSIGMA(3,1) =-C
      DSIGMA(3,2) =-S
      DSIGMA(3,3) = C
      DSIGMA(3,4) = S
C
C ......DILATANCE..........
      DSIGMA(4,1) = S
      DSIGMA(4,2) =-C
      DSIGMA(4,3) =-S
      DSIGMA(4,4) = C
C
      END
