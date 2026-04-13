      SUBROUTINE ER2NOD(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  SURFAC,LSURFA,AE)
C *********************************************************************
C
C     BUT:  CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR D'UN
C     ~~~   ELEMENT DE LIAISON LINK2NOD
C
C     PARAMETRES D'ENTREE :
C     ~~~~~~~~~~~~~~~~~~~
C     SURFAC(1) : MODULE DE REACTION AU CISAILLEMENT(KH)
C     SURFAC(2) : MODULE DE REACTION A LA DILATANCE(KV)
C     SURFAC(3) : SURFACE DE CONTACT
C     SURFAC(4) : ORINTATION DE L'ELEMENT PAR RAPPORT AU REP. GLOBAL
C
C     PARAMETRES DE SORTIE :
C     ~~~~~~~~~~~~~~~~~~~~
C     AE        : MATRICE DE RAIDEUR DE L'ELEMENT
C     ~~          SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS
C                 ET DE LA GAUCHE VERS LA DROITE EST STOCKEE
C ======================================================================
C     PROGRAMMEUR:  N.TAKORABET CEBTP/SES ST-REMY (PARIS) NOV/1986
C ======================================================================
      DOUBLE PRECISION AE(*),SURFAC(*),A,KH,KV,TETA,C,S,C2,S2,SC
      COMMON/THELA0/I,INDICS,K,L,KH,KV,A,TETA,S,C,C2,S2,SC,NWW(1002)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC = 1
      NMMAST= 10*NBREMO
C
      IF (NOCAL.EQ.2) GO TO 10
      NINDI = 1
      LSURFA= 4*NBREMO
      RETURN
   10 CONTINUE
      CALL AZEROD(1,1,10,AE)
C
      IF(INDICS.NE.1) THEN
C
          KH   = SURFAC(1)
          KV   = SURFAC(2)
          A    = SURFAC(3)
          TETA = SURFAC(4)*(3.1415927/180.)
          S    = DSIN(TETA)
          C    = DCOS(TETA)
          C2   = C*C
          S2   = S*S
          SC   = S*C
C
          INDICS=1
      ENDIF
C
C     CALCUL DE LA RAIDEUR ELEMENTAIRE
C     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      AE(1) = A*(KH*C2 + KV*S2)
      AE(2) = A*(KH*SC - KV*SC)
      AE(3) = A*(KH*S2 + KV*C2)
      AE(4) =-A*(KH*C2 + KV*S2)
      AE(5) =-A*(KH*SC - KV*SC)
      AE(6) = AE(1)
      AE(7) = AE(5)
      AE(8) =-AE(3)
      AE(9) = AE(2)
      AE(10)= AE(3)
C
      END
