      SUBROUTINE ECCQFA(M,AXNOD,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     +            X,Y,Z,SURM,LSURM,NONO,NSIGMA,SIGMA,DSIGMA,LXNOD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU TABLEAU DES CONTRAINTES POUR L'ELEMENT DE COQUE
C  ---   TRIACQFA. COUPLAGE DE L'ELEMENT DE MEMBRANE TRIA2P1D ET DE
C        L'ELEMENT DE PLAQUE TRIADKTP
C PARAMETRES D'ENTREE:
C  NOCAL : NO D'APPEL DU SP  1: INITIALISATION DES CARACTERISTIQUES DU
C                               TABLEAU DES CONTRAINTES
C                            2: CALCUL DE CE TABLEAU
C  NOTEL : NOTEL(1) > 0 => MATERIAU ISOTROPE
C                   <0   =>  '   '   ANISOTROPE
C  NMMAST: NBRE DE MOTS DU TABLEAU
C  NTYTA : TYPE DU TABLEAU   (5:REELLE DOUBLE PRECISION)
C  NINDI : NBRE D'INDICES (1)
C  NSTOC : CODE DE STOCKAGE (ICI -1=NON SYMMETRIQUE)
C  X,Y,Z : COORDONNEES DES SOMMETS DE L'ELEMENT
C  SURM  : CAS ISOTROPE: SURM(1)=MODULE DE YOUNG
C                        SURM(2)=COEFFICIENT DE POISSON
C                        SURM(3)=EPAISSEUR
C                        SURM(4)=0 CONTRAINTES GLOBALES
C                        SURM(4)=1 CONTRAINTES LOCALES
C          CAS ANISOTROPE: PAS ENCORE PROGRAMME
C  LSURM : NBRE DE MOTS DU TABLEAU SURM
C  AXNOD : TABLEAU DES AXES NODAUX
C  LXNOD : NBRE DE MOTS DU TABLEAU AXNOD
C   NONO : NONO(J)=I => LE J-EME NOEUD DE L'ELEMENT EST
C                       LE I-EME NOEUD GLOBAL
C PARAMETRES RESULTATS:
C  NSIGMA: TABLEAU ENTIER DECRIVANT LES 2 TABLEAUX QUI SUIVENT
C  SIGMA : TABLEAU (R.S.P.) CONTENANT LES COORDONNEES DU BARYCENTRE
C  DSIGMA: TABLEAU DES CONTRAINTES (DOUBLE PRECISION)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: P. SAMIER                JUILLET 1985
C ....................................................................
      DIMENSION M(*),NOTEL(*),AXNOD(*),NONO(*),NSIGMA(10),
     +          SIGMA(4),DSIGMA(*),SURM(*),X(*),Y(*),Z(*)
      DOUBLE PRECISION X21,X31,Y21,Y31,X32,Y32,DELTA,DELTA1,ES,E,
     +  D,DS,T,YOUNG,POISON,EPAISS,COEFF,DXHX,DXHY,DYHX,DYHY,XKSI,
     +  YNETA,BID,B,A,AUS,DEP,S,AUX
      DOUBLE PRECISION AL4,AL5,AL6,P4,P5,P6,T4,T5,T6,Q4,Q5,Q6,R4,R5,R6
      DOUBLE PRECISION SURM,DSIGMA,AXNOD
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/THELA0/INDICV,INDICS,INDICE,INDICP,X21,X31,Y21,Y31,X32,
     +  Y32,DELTA,DELTA1,ES(6),E(6),D(6),DS(6),T(3,3),CSI(3),ETA(3),
     +  YOUNG,POISON,EPAISS,COEFF,DXHX(9),DXHY(9),DYHX(9),DYHY(9),XKSI,
     +  YNETA,BID(4),B(3,9),A(18,18),AUS(3,3),DEP(9),S,AUX(9,3),NN(46)
  100 FORMAT(//,1X,'ERREUR ECCQFA:LOPT=',I3,' CAS ANISOTROPE PAS ENCORE
     + PROGRAMME')
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      LOPT=NOTEL(1)
      IF (LOPT.LT.0) THEN
      WRITE (IMPRIM,100) LOPT
      STOP
      ENDIF
      NMMAST=14 + 108*NBREMO 
      NSTOC=-1
      IF(NOCAL-1) 3,3,4
    3 NINDI=1
      LSURM=6*NBREMO
      RETURN
    4 IF(INDICS) 5,5,6
    5 CALL LOCALE(X,Y,Z,T,CSI,ETA)
      X21    = CSI(2) - CSI(1)
      Y21    = ETA(2) - ETA(1)
      X31    = CSI(3) - CSI(1)
      Y31    = ETA(3) - ETA(1)
      X32    = CSI(3) - CSI(2)
      Y32    = ETA(3) - ETA(2)
      DELTA  = X21*Y31 - X31*Y21
      DELTA1 = 1./DELTA
      INDICS = 2
    6 CONTINUE
      IF(INDICE) 7,7,10
    7 YOUNG  = SURM(1)
      POISON = SURM(2)
      EPAISS = SURM(3)
C
C  MATRICE ELASTICITE DE MEMBRANE
C
      COEFF = YOUNG * EPAISS / (1.D+00 - POISON*POISON)
      ES(1)     = COEFF
      ES(2)     = COEFF*POISON
      ES(3)     = COEFF
      ES(4)     = 0.
      ES(5)     = 0.
      ES(6)     = COEFF * (1.D+00 - POISON) / 2.D+00
C
C  MATRICE ELASTICITE DE PLAQUE
C
C  MATRICE [ D ] (SYMETRIQUE STOKEE SOUS FORME TRIANGULAIRE => DS(6))
C             3*3
      COEFF  = YOUNG*EPAISS**3/(12.D0*(1.D0-POISON**2))
      DS(1) = COEFF
      DS(2) = COEFF * POISON
      DS(3) = COEFF
      DS(4) = 0.
      DS(5) = 0.
      DS(6) = COEFF * ( 1.D0 - POISON ) / 2.D0
      INDICE = 1
   10 CONTINUE
      NM=108
      DO 9 I=1,NM
    9 DSIGMA(I)=0.D0
      DO 20 J=1,6
      D(J) = DS(J) * DELTA1
   20 CONTINUE
C
C   CALCUL DES CONTRAINTES ELEMENTAIRES DE PLAQUE
C    3*9  TERMES
C
C  CALCUL DES LK ,PK ,TK ,QK ,RK
C                 (CF. J.L. BATOZ)
      AL4    = X32**2 + Y32**2
      AL5    = X31**2 + Y31**2
      AL6    = X21**2 + Y21**2
      P4     = 6.D0 * X32 / AL4
      P5     = - 6.D0 * X31 / AL5
      P6     = 6.D0 * X21 / AL6
      T4     = 6.D0 * Y32 / AL4
      T5     = - 6.D0 * Y31 / AL5
      T6     = 6.D0 * Y21 / AL6
      Q4     = 3.D0 * X32 * Y32 / AL4
      Q5     = 3.D0 * X31 * Y31 / AL5
      Q6     = 3.D0 * X21 * Y21 / AL6
      R4     = 3.D0 * Y32 * Y32 / AL4
      R5     = 3.D0 * Y31 * Y31 / AL5
      R6     = 3.D0 * Y21 * Y21 / AL6
C
C
C  CALCUL DES MATRICES [DX_HX] , [DY_HX] , [DX_HY] , [DY_HY]
C                           1*9       1*9       1*9       1*9
C
      XKSI  = 1.D0 / 3.D0
      YNETA = XKSI
      DXHX(1) = P6 * ( 1.D0 - 2.D0 * XKSI ) + ( P5 - P6 ) * YNETA
      DXHX(2) = Q6 * ( 1.D0 - 2.D0 * XKSI ) - ( Q5 + Q6 ) * YNETA
      DXHX(3) = -4.D0 + 6.D0 * ( XKSI + YNETA ) +
     +          R6 * ( 1.D0 - 2.D0 * XKSI ) - YNETA * ( R5 + R6 )
      DXHX(4) = - P6 * ( 1.D0 - 2.D0 * XKSI ) + ( P4 + P6 )*YNETA
      DXHX(5) = Q6 * ( 1.D0 - 2.D0 * XKSI ) - ( Q6 - Q4 ) * YNETA
      DXHX(6) = -2.D0 + 6.D0 * XKSI + R6 * ( 1.D0 - 2.D0 * XKSI )
     +        + ( R4 - R6 ) * YNETA
      DXHX(7) = - ( P5 + P4 ) * YNETA
      DXHX(8) =   ( Q4 - Q5 ) * YNETA
      DXHX(9) = - ( R5 - R4 ) * YNETA
C
      DYHX(1) = - P5 * ( 1.D0 - 2.D0 * YNETA ) - ( P6 - P5 )*XKSI
      DYHX(2) = Q5 * ( 1.D0 - 2.D0 * YNETA ) - ( Q5 + Q6 ) * XKSI
      DYHX(3) = - 4.D0 + 6.D0 * ( XKSI + YNETA ) +
     +          R5 * ( 1.D0 - 2.D0 * YNETA ) - XKSI * ( R5 + R6 )
      DYHX(4) =   ( P4 + P6 ) * XKSI
      DYHX(5) =   ( Q4 - Q6 ) * XKSI
      DYHX(6) = - ( R6 - R4 ) * XKSI
      DYHX(7) = P5 * ( 1.D0 - 2.D0 * YNETA ) - ( P4 + P5 ) * XKSI
      DYHX(8) = Q5 * ( 1.D0 - 2.D0 * YNETA ) + ( Q4 - Q5 ) * XKSI
      DYHX(9) = -2.D0 + 6.D0 * YNETA + ( R4 - R5 ) * XKSI
     +        + R5 * ( 1.D0 - 2.D0 * YNETA )
C
      DXHY(1) = T6 * ( 1.D0 - 2.D0 * XKSI ) + ( T5 - T6 ) * YNETA
      DXHY(2) = 1.D0 + R6 * ( 1.D0 - 2.D0 * XKSI )
     +        - ( R5 + R6 ) * YNETA
      DXHY(3) = - Q6 * ( 1.D0 - 2.D0 * XKSI ) + YNETA*( Q5 + Q6 )
      DXHY(4) = - T6 * ( 1.D0 - 2.D0 * XKSI ) + ( T4 + T6 )*YNETA
      DXHY(5) = - 1.D0 + R6 * ( 1.D0 - 2.D0 * XKSI )
     +        + ( R4 - R6 ) * YNETA
      DXHY(6) = - Q6 * ( 1.D0 - 2.D0 * XKSI ) - ( Q4 - Q6 )*YNETA
      DXHY(7) = - ( T4 + T5 ) * YNETA
      DXHY(8) =   ( R4 - R5 ) * YNETA
      DXHY(9) = - ( Q4 - Q5 ) * YNETA
C
      DYHY(1) = - T5 * ( 1.D0 - 2.D0 * YNETA ) - ( T6 - T5 )*XKSI
      DYHY(2) = 1.D0 + R5 * ( 1.D0 - 2.D0 * YNETA )
     +        - ( R5 + R6 ) * XKSI
      DYHY(3) = - Q5 * ( 1.D0 - 2.D0 * YNETA ) + XKSI*( Q5 + Q6 )
      DYHY(4) =   ( T4 + T6 ) * XKSI
      DYHY(5) =   ( R4 - R6 ) * XKSI
      DYHY(6) = - ( Q4 - Q6 ) * XKSI
      DYHY(7) = T5 * ( 1.D0 - 2.D0 * YNETA ) - ( T4 + T5 )*XKSI
      DYHY(8) = - 1.D0 + R5 * ( 1.D0 - 2.D0 * YNETA )
     +        + ( R4 - R5 ) * XKSI
      DYHY(9) = - Q5 * ( 1.D0 - 2.D0 * YNETA ) - ( Q4 - Q5 )*XKSI
C
C  CALCUL DE LA MATRICE [ B ] (CF. J.L. BATOZ)
C                          3*9
      DO 85  J = 1 , 9
      B(1,J)  =   Y31 * DXHX(J) - Y21 * DYHX(J)
      B(2,J)  = - X31 * DXHY(J) + X21 * DYHY(J)
      B(3,J)  = - X31 * DXHX(J) + X21 * DYHX(J)
     +          + Y31 * DXHY(J) - Y21 * DYHY(J)
   85 CONTINUE
C
C  CALCUL DE DSIGMA ( PASSAGE AU RANGEMENT PAR D.L. )
C
        K      = 16
        DO 94 J = 1 , 3
          DSIGMA( K     ) = D(1) * B(1,J) + D(2) * B(2,J)
          DSIGMA( K + 1 ) = D(2) * B(1,J) + D(3) * B(2,J)
          DSIGMA( K + 2 ) = - D(6) * B(3,J)
          K               = K + 6
   94   CONTINUE
        K      = 52
        DO 95 J = 4 , 6
          DSIGMA( K     ) = D(1) * B(1,J) + D(2) * B(2,J)
          DSIGMA( K + 1 ) = D(2) * B(1,J) + D(3) * B(2,J)
          DSIGMA( K + 2 ) = - D(6) * B(3,J)
          K               = K + 6
   95   CONTINUE
        K      = 88
        DO 96 J = 7 , 9
          DSIGMA( K     ) = D(1) * B(1,J) + D(2) * B(2,J)
          DSIGMA( K + 1 ) = D(2) * B(1,J) + D(3) * B(2,J)
          DSIGMA( K + 2 ) = - D(6) * B(3,J)
          K               = K + 6
   96   CONTINUE
C
C   CALCUL DES CONTRAINTES ELEMENTAIRES DE MEMBRANE
C      3*6  TERMES
C
C LES 3 PREMIERS TERMES DONNENT LA CONTRIBUTION DE UX1 AUX 3 COMPOSANTES
C DE SIGMA
C LES 3 SUIVANTS DONNENT LA CONTRIBUTION DE UY1
C
C LES 3 DERNIERS DONNENT LA CONTRIBUTION DE UY3
C
C
      DO 120 J=1,6
      E(J) = ES(J) * DELTA1
  120 CONTINUE
      DSIGMA(1 ) = - E(1)*Y32 + E(4)*X32
      DSIGMA(7 ) =   E(2)*X32 - E(4)*Y32
      DSIGMA(37) =   E(1)*Y31 - E(4)*X31
      DSIGMA(43) = - E(2)*X31 + E(4)*Y31
      DSIGMA(73) = - E(1)*Y21 + E(4)*X21
      DSIGMA(79) =   E(2)*X21 - E(4)*Y21
C
C         SIGMA22
C
      DSIGMA(2 ) = - E(2)*Y32 + E(5)*X32
      DSIGMA(8 ) =   E(3)*X32 - E(5)*Y32
      DSIGMA(38) =   E(2)*Y31 - E(5)*X31
      DSIGMA(44) = - E(3)*X31 + E(5)*Y31
      DSIGMA(74) = - E(2)*Y21 + E(5)*X21
      DSIGMA(80) =   E(3)*X21 - E(5)*Y21
C
C         SIGMA12
C
      DSIGMA(3 ) = - E(4)*Y32 + E(6)*X32
      DSIGMA(9 ) =   E(5)*X32 - E(6)*Y32
      DSIGMA(39) =   E(4)*Y31 - E(6)*X31
      DSIGMA(45) = - E(5)*X31 + E(6)*Y31
      DSIGMA(75) = - E(4)*Y21 + E(6)*X21
      DSIGMA(81) =   E(5)*X21 - E(6)*Y21
C
C  LE TABLEAU DES CONTRAINTES EST DE TAILLE 6*18
C
C    LES TERMES 1 @ 6 CORRESPONDENT @ UX1
C    (1 @ 3 ) POUR LES TERMES DE MEMBRANE ET 4 @ 6 POUR LA FLEXION
C    LES TERMES 7 @ 12 CORRESPONDENT @ UY1
C    LES TERMES 13 @ 18 CORRESPONDENT @ UZ1
C    LES TERMES 19 @ 24 CORRESPONDENT @ RX1
C    LES TERMES 25 @ 30 CORRESPONDENT @ RY1
C    LES TERMES 31 @ 36 CORRESPONDENT @ RZ1
C
C
C   INITIALISATION DU TABLEAU DECRIVANT LE TABLEAU DES CONTRAINTES
C
C     NSIGMA(1)=1    NECESSAIRE
C     NSIGMA(2)=10   DECALAGE DE 10 MOTS POUR LE TABLEAU NSIGMA
C     NSIGMA(3)=14   DECALAGE DE 14 MOTS POUR SIGMA ET NSIGMA
C     NSIGMA(4)=2    SIGMA TYPE 2 SIMPLE PRECISION
C     NSIGMA(5)=3    NOMBRE DE COORDONNEES
C     NSIGMA(6)=1    NOMBRE DE POINTS DE CALCUL
C     NSIGMA(7)=5    DSIGMA TYPE 5 : DOUBLE PRECISION
C     NSIGMA(8)=6    NOMBREDE COMPOSANTES DE DSIGMA
C     NSIGMA(9)=18   NOMBRE DE DDL DE L ELEMENT
C     NSIGMA(10)=0   ELASTIQUE CLASSIQUE
C
      NSIGMA(1)=1
      NSIGMA(2)=10
      NSIGMA(3)=14
      NSIGMA(4)=2
      NSIGMA(5)=3
      NSIGMA(6)=1
      NSIGMA(7)=NTYTA
      NSIGMA(8)=6
      NSIGMA(9)=18
      NSIGMA(10)=0
C
C   COORDONNEES DU POINT DE CALCUL
C
      SIGMA(1)=(X(1)+X(2)+X(3))/3.
      SIGMA(2)=(Y(1)+Y(2)+Y(3))/3.
      SIGMA(3)=(Z(1)+Z(2)+Z(3))/3.
      SIGMA(4)=0.
C
C  CHANGEMENT DE REPERE  LOCAL -> GLOBAL
C
      DO 18 I=1,6
      K=I
      DO 17 JBLOC=1,6
      DO 15 JC=1,3
      S=0.D0
      KK=K
      DO 14 IR=1,3
      S=S+DSIGMA(KK)*T(IR,JC)
   14 KK=KK+6
   15 DEP(JC)=S
      KK=K
      DO 16 JC=1,3
      DSIGMA(KK)=DEP(JC)
   16 KK=KK+6
   17 K=K+18
   18 CONTINUE
C
C  CHANGEMENT DE REPERE GLOBAL -> NODAL
C
C CAS USUEL (LXNOD=1)
C
   21 IF(LXNOD.EQ.1)GO TO 40
      KA=0
      DO 34 IN=1,3
      NOEUD=NONO(IN)
      IAX=(NOEUD-1)*9+1
      KBLOC=0
      DO 33 JBLOC=1,2
      DO 32 I=1,6
      K=KA+KBLOC+I
      IA=IAX
      DO 30 IR=1,3
      IAA=IA
      KK=K
      S=0.D0
      DO 29 IC=1,3
      S=S+DSIGMA(KK)*AXNOD(IAA)
      IAA=IAA+3
   29 KK=KK+6
      DEP(IR)=S
   30 IA=IA+1
      KK=K
      DO 31 J=1,3
      DSIGMA(KK)=DEP(J)
   31 KK=KK+6
   32 CONTINUE
   33 KBLOC=KBLOC+18
   34 KA=KA+36
   40 RETURN
C
C DECALAGE DE 14 MOTS  EFFECTUE PAR ADRESSAGE DE AE A L'APPEL
C
      END
