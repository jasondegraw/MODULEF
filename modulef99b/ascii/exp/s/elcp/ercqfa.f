      SUBROUTINE ERCQFA(M,AXNOD,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,
     +                 NSTOC,X,Y,Z,SUR,LSUR,NONO,AE,LXNOD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE RIGIDITE POUR L'ELEMENT DE COQUE
C  ---   TRIACQFA. COUPLAGE DE L'ELEMENT DE MEMBRANE TRIA2P1D ET
C        DE L'ELEMENT DE PLAQUE TRIADKTP
C  PARAMETRES D'ENTREE:
C   NOCAL : NO D'APPEL DU SP  1:INITIALISATION DES CARACTERISTIQUES DE
C                               LA MATRICE
C                             2:CALCUL DE CETTE MATRICE
C   NOTEL : NOTEL(1) > 0 => ISOTROPE
C             '      < 0 => ANISOTROPE : NON PROGRAMME
C   NMMAST: NBRE DE MOTS DE LA MATRICE
C   NTYTA : TYPE DE LA MATRICE(5:REELLE DOUBLE PRECISION)
C   NINDI : NBRE D'INDICES (1)
C   NSTOC : CODE DE STOCKAGE (ICI=1:SYMMETRIQUE)
C   X,Y,Z : COORDONNEES DES SOMMETS DE L'ELEMENT
C   SUR   : CAS ISOTROPE:SUR(1)=MODULE DE YOUNG
C                        SUR(2)=COFFICIENT DE POISSON
C                        SUR(3)=EPAISSEUR
C                        SUR(4)=0. CONTRAINTES GLOBALES
C                        SUR(4)=1. CONTRAINTES LOCALES
C           CAS ANISOTROPE: PAS ENCORE PROGRAMME
C   LSUR  : NBRE DE MOTS DU TABLEAU SUR
C   AXNOD : TABLEAU DES AXES NODAUX
C   LXNOD : NBRE DE MOTS DU TABLEAU AXNOD
C   NONO  : NONO(J)=I => LE J-EME NOEUD DE L'ELEMENT EST
C                        LE I-EME NOEUD GLOBAL
C  PARAMETRES RESULTATS:
C   AE    : MATRICE DE RIGIDITE DE L'ELEMENT. SEULE LA PARTIE SUPERIEURE
C           DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE EST STOCKEE.
C           A(18,18) DONNE AE(171)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: P. SAMIER                   JUILLET 1985
C ....................................................................
      DOUBLE PRECISION X21,X31,Y21,Y31,X32,Y32,DELTA,DELTA1,ES,E,D,DS,
     +     T,YOUNG,POISON,EPAISS,COEFF,DXHX,DXHY,DYHX,DYHY,XKSI,YNETA,
     +     B,A,AUS,DEP,S,AUX
      DOUBLE PRECISION SUR,AE,AXNOD
      DOUBLE PRECISION T5,T6,R4,R5,R6,AL4,AL5,AL6,P4,P5,P6,Q4,Q5,Q6,T4
      DIMENSION AE(*),NONO(*),AXNOD(*),SUR(*),NOTEL(*),
     +         X(*),Y(*),Z(*),M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/THELA0/INDICV,INDICS,INDICE,INDICP,X21,X31,Y21,Y31,X32,
     +         Y32,DELTA,DELTA1,ES(6),E(6),D(6),DS(6),T(3,3),CSI(3),
     +         ETA(3),YOUNG,POISON,EPAISS,COEFF,DXHX(9),DXHY(9),
     +         DYHX(9),DYHY(9),XKSI(3),YNETA(3),B(3,9),A(18,18),
     +         AUS(3,3),DEP(9),S,AUX(9,3),NN(46)
  100 FORMAT(//,1X,'ERREUR ERCQFA:LOPT=',I3,' CAS ANISOTROPE PAS ENCORE
     + PROGRAMME')
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      LOPT=NOTEL(1)
      IF (LOPT.LT.0) THEN
      WRITE (IMPRIM,100) LOPT
      STOP
      ENDIF
      NMMAST= 171*NBREMO
      NSTOC=1
      IF(NOCAL-1)1,1,2
    1 NINDI=1
      LSUR=6*NBREMO
      RETURN
    2 IF(INDICS)3,3,4
    3 CALL LOCALE(X,Y,Z,T,CSI,ETA)
      X21    = CSI(2) - CSI(1)
      Y21    = ETA(2) - ETA(1)
      X31    = CSI(3) - CSI(1)
      Y31    = ETA(3) - ETA(1)
      X32    = CSI(3) - CSI(2)
      Y32    = ETA(3) - ETA(2)
      DELTA  = X21*Y31 - X31*Y21
      DELTA1 = 1./DELTA
      INDICS = 2
    4 CONTINUE
      IF(INDICE)5,5,10
C
C   CALCUL DE LA MATRICE D ELASTICITE MEMBRANE
C
    5 YOUNG  = SUR(1)
      POISON = SUR(2)
      EPAISS = SUR(3)
      COEFF = YOUNG * EPAISS / (1.D+00 - POISON*POISON)
      ES(1)  = COEFF
      ES(2)  = COEFF *POISON
      ES(3)  = COEFF
      ES(4)  = 0.
      ES(5)  = 0.
      ES(6)  = COEFF * (1.D+00 - POISON) / 2.D+00
C
C   CALCUL DE LA MATRICE D ELASTICITE PLAQUE
C
C
C  MATRICE   D ] (SYMETRIQUE STOKEE SOUS FORME TRIANGULAIRE => DS(6))
C             3*3
      COEFF  = YOUNG*EPAISS**3/(12.D0*(1.D0-POISON**2))
      DS(1) = COEFF
      DS(2) = COEFF * POISON
      DS(3) = COEFF
      DS(4) = 0.
      DS(5) = 0.
      DS(6) = COEFF * ( 1.D0 - POISON ) * 0.5
      INDICE = 1
   10 CONTINUE
      XKSI(1)=0.5
      XKSI(2)=0.5
      XKSI(3)=0.
      YNETA(1)=0.
      YNETA(2)=0.5
      YNETA(3)=0.5
      S=DELTA1/6.
      DO 32 J=1,6
   32 D(J) = DS(J) * S
C
C  CALCUL DES LK ,PK ,QK ,TK ,RK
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
      R4     = 3.D0 * Y32 ** 2 / AL4
      R5     = 3.D0 * Y31 ** 2 / AL5
      R6     = 3.D0 * Y21 ** 2 / AL6
C
C   CALCUL DE LA MATRICE DE RAIDEUR PLAQUE  ELEMENT DKT
C
C
C  BOUCLE SUR LES 3 POINTS D'INTEGRATION NUMERIQUES
C   ( MILIEU DES 3 COTES DU TRIANGLE DE REFERENCE )
C
      DO 7 I = 1 , 3
C
C  CALCUL DES MATRICES [DX_HX] , [DY_HX] , [DX_HY] , [DY_HY]
C                           1*9       1*9       1*9       1*9
      DXHX(1) = P6 * ( 1.D0 - 2.D0 * XKSI(I) ) + ( P5 - P6 ) * YNETA(I)
      DXHX(2) = Q6 * ( 1.D0 - 2.D0 * XKSI(I) ) - ( Q5 + Q6 ) * YNETA(I)
      DXHX(3) = -4.D0 + 6.D0 * ( XKSI(I) + YNETA(I) ) +
     +          R6 * ( 1.D0 - 2.D0 * XKSI(I) ) - YNETA(I) * ( R5 + R6 )
      DXHX(4) = - P6 * ( 1.D0 - 2.D0 * XKSI(I) ) + ( P4 + P6 )*YNETA(I)
      DXHX(5) = Q6 * ( 1.D0 - 2.D0 * XKSI(I) ) - ( Q6 - Q4 ) * YNETA(I)
      DXHX(6) = -2.D0 + 6.D0 * XKSI(I) + R6 * ( 1.D0 - 2.D0 * XKSI(I) )
     +        + ( R4 - R6 ) * YNETA(I)
      DXHX(7) = - ( P5 + P4 ) * YNETA(I)
      DXHX(8) =   ( Q4 - Q5 ) * YNETA(I)
      DXHX(9) = - ( R5 - R4 ) * YNETA(I)
C
      DYHX(1) = - P5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( P6 - P5 )*XKSI(I)
      DYHX(2) = Q5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( Q5 + Q6 ) * XKSI(I)
      DYHX(3) = - 4.D0 + 6.D0 * ( XKSI(I) + YNETA(I) ) +
     +          R5 * ( 1.D0 - 2.D0 * YNETA(I) ) - XKSI(I) * ( R5 + R6 )
      DYHX(4) =   ( P4 + P6 ) * XKSI(I)
      DYHX(5) =   ( Q4 - Q6 ) * XKSI(I)
      DYHX(6) = - ( R6 - R4 ) * XKSI(I)
      DYHX(7) = P5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( P4 + P5 ) * XKSI(I)
      DYHX(8) = Q5 * ( 1.D0 - 2.D0 * YNETA(I) ) + ( Q4 - Q5 ) * XKSI(I)
      DYHX(9) = -2.D0 + 6.D0 * YNETA(I) + ( R4 - R5 ) * XKSI(I)
     +        + R5 * ( 1.D0 - 2.D0 * YNETA(I) )
C
      DXHY(1) = T6 * ( 1.D0 - 2.D0 * XKSI(I) ) + ( T5 - T6 ) * YNETA(I)
      DXHY(2) = 1.D0 + R6 * ( 1.D0 - 2.D0 * XKSI(I) )
     +        - ( R5 + R6 ) * YNETA(I)
      DXHY(3) = - Q6 * ( 1.D0 - 2.D0 * XKSI(I) ) + YNETA(I)*( Q5 + Q6 )
      DXHY(4) = - T6 * ( 1.D0 - 2.D0 * XKSI(I) ) + ( T4 + T6 )*YNETA(I)
      DXHY(5) = - 1.D0 + R6 * ( 1.D0 - 2.D0 * XKSI(I) )
     +        + ( R4 - R6 ) * YNETA(I)
      DXHY(6) = - Q6 * ( 1.D0 - 2.D0 * XKSI(I) ) - ( Q4 - Q6 )*YNETA(I)
      DXHY(7) = - ( T4 + T5 ) * YNETA(I)
      DXHY(8) =   ( R4 - R5 ) * YNETA(I)
      DXHY(9) = - ( Q4 - Q5 ) * YNETA(I)
C
      DYHY(1) = - T5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( T6 - T5 )*XKSI(I)
      DYHY(2) = 1.D0 + R5 * ( 1.D0 - 2.D0 * YNETA(I) )
     +        - ( R5 + R6 ) * XKSI(I)
      DYHY(3) = - Q5 * ( 1.D0 - 2.D0 * YNETA(I) ) + XKSI(I)*( Q5 + Q6 )
      DYHY(4) =   ( T4 + T6 ) * XKSI(I)
      DYHY(5) =   ( R4 - R6 ) * XKSI(I)
      DYHY(6) = - ( Q4 - Q6 ) * XKSI(I)
      DYHY(7) = T5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( T4 + T5 )*XKSI(I)
      DYHY(8) = - 1.D0 + R5 * ( 1.D0 - 2.D0 * YNETA(I) )
     +        + ( R4 - R5 ) * XKSI(I)
      DYHY(9) = - Q5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( Q4 - Q5 )*XKSI(I)
C
C  CALCUL DE LA MATRICE [ B ] (CF. J.L. BATOZ)
C                          3*9
      DO 16  J = 1 , 9
      B(1,J)  =   Y31 * DXHX(J) - Y21 * DYHX(J)
      B(2,J)  = - X31 * DXHY(J) + X21 * DYHY(J)
      B(3,J)  = - X31 * DXHX(J) + X21 * DYHX(J)
     +          + Y31 * DXHY(J) - Y21 * DYHY(J)
   16 CONTINUE
C                                 T
C  CALCUL DU PRODUIT [ AE ] = [ B ] * [ D ] * [ B ]
C                        9*9     9*3     3*3     3*9
C     ( [ AE ] SYMETRIQUE STOKEE SOUS FORME PROFIL => AE(45) )
C
      CALL TABAXD(9,3,B,D,AE,AUX,I)
    7 CONTINUE
C
C    AJOUT DANS LA RIGIDITE GLOBALE DE LA RIGIDITE PLAQUE
C
      DO 15 I=1,18
      DO 15 J=1,18
   15 A(I,J)=0.D0
      K1=6
      K2=6
      K=0
      DO 27 I=1,9
      DO 26 J=1,I
      K=K+1
      A(K1+I,K2+J)=AE(K)
      A(K2+J,K1+I)=AE(K)
   26 CONTINUE
   27 CONTINUE
C
C    AJOUT DANS LA RIGIDITE GLOBALE DE LA RIGIDITE EN ROTZ
C
C **********************************************************
C SOUS MATRICE (3,3)    TERMES DIAGONAUX = E*H*10-9*DELTA
C                       TERMES HORS DIAGONAUX = -0.5*TERMES DIAGONAUX
C METHODE ZIENCKIEWICH
C
C **********************************************************
      K1=15
      K2=15
      T4 =YOUNG*EPAISS*1.D-8*DELTA
      T5 =-T4*0.5
      DO 29 I=1,3
      DO 28 J=1,3
   28 A(K1+I,K2+J)=T5
   29 A(K1+I,K1+I)=T4
C **********************************************************
C
C **********************************************************
C
C   CALCUL DE LA MATRICE DE MEMBRANE
C
      S=DELTA1*0.5
      DO 31 J=1,6
   31 E(J) = ES(J) * S
C
C  -----      COEFFICIENT DE LA MATRICE ELEMENTAIRE     -----
C
      AE(1)  =   E(1)*Y32*Y32 - 2D0*E(4)*X32*Y32          + E(6)*X32*X32
      AE(4)  = - E(1)*Y31*Y32 + E(4)*(X31*Y32 + X32*Y31)  - E(6)*X31*X32
      AE(6)  =   E(1)*Y31*Y31 - 2D0*E(4)*X31*Y31          + E(6)*X31*X31
      AE(11) =   E(1)*Y21*Y32 - E(4)*(X21*Y32 + X32*Y21)  + E(6)*X21*X32
      AE(13) = - E(1)*Y21*Y31 + E(4)*(X21*Y31 + X31*Y21)  - E(6)*X21*X31
      AE(15) =   E(1)*Y21*Y21 - 2D0*E(4)*X21*Y21          + E(6)*X21*X21
      AE(2)  = - (E(2) + E(6))*X32*Y32 + E(4)*Y32*Y32     + E(5)*X32*X32
      AE(5)  =   E(2)*X32*Y31 - E(4)*Y32*Y31-E(5)*X32*X31 + E(6)*X31*Y32
      AE(12) = - E(2)*X32*Y21 + E(4)*Y32*Y21+E(5)*X32*X21 - E(6)*X21*Y32
      AE(3)  =   E(3)*X32*X32 - 2D0*E(5)*X32*Y32          + E(6)*Y32*Y32
      AE(7)  =   E(2)*X31*Y32 - E(4)*Y31*Y32-E(5)*X31*X32 + E(6)*X32*Y31
      AE(9)  = - (E(2) + E(6))*X31*Y31 + E(4)*Y31*Y31     + E(5)*X31*X31
      AE(14) =   E(2)*X31*Y21 - E(4)*Y31*Y21-E(5)*X31*X21 + E(6)*X21*Y31
      AE(8)  = - E(3)*X31*X32 + E(5)*(X32*Y31 + X31*Y32)  - E(6)*Y31*Y32
      AE(10) =   E(3)*X31*X31 - 2D0*E(5)*X31*Y31          + E(6)*Y31*Y31
      AE(16) = - E(2)*X21*Y32 + E(4)*Y21*Y32+E(5)*X21*X32 - E(6)*X32*Y21
      AE(18) =   E(2)*X21*Y31 - E(4)*Y21*Y31-E(5)*X21*X31 + E(6)*X31*Y21
      AE(20) = - (E(2) + E(6))*X21*Y21 + E(4)*Y21*Y21     + E(5)*X21*X21
      AE(17) =   E(3)*X21*X32 - E(5)*(X32*Y21 + X21*Y32)  + E(6)*Y21*Y32
      AE(19) = - E(3)*X21*X31 + E(5)*(X31*Y21 + X21*Y31)  - E(6)*Y21*Y31
      AE(21) =   E(3)*X21*X21 - 2D0*E(5)*X21*Y21          + E(6)*Y21*Y21
C
C   A(18,18): MATRICE DE COQUE
C   A(I,J), (J=1,6,  I=1,6) CONTIENT LA MATRICE DE MEMBRANE
C
C   A(I,J), (J=7,15, I=7,15) CONTIENT LA MATRICE DE PLAQUE
C
C   A(I,J), (J=16,18,  I=16,18) CONTIENT LA PARTIE ASSOCIEE
C                              A LA ROTATION EN Z.
C
      K=0
      DO 51 I=1,6
      DO 50 J=1,I
      K=K+1
      A(I,J)=AE(K)
      A(J,I)=AE(K)
   50 CONTINUE
   51 CONTINUE
C
C
C   RE-AMENAGEMENT DE A(18,18): MATRICE DE COQUE
C
C   LIGNES ET COLONNES  1 @ 6  CORRESPONDENT AU D D L DU NOEUD 1
C
C   LIGNES ET COLONNES  7 @ 12  CORRESPONDENT AU D D L DU NOEUD 2
C
C   LIGNES ET COLONNES  13 @ 18 CORRESPONDENT AU D D L DU NOEUD 3
C
C
      IOPT=1
      CALL SCRICA(A,18,18,IOPT)
C
C  CHANGEMENT DE REPERE: LOCAL -> GLOBAL
C
C
C  PRODUIT TRANSPOSEE(T)*A*T
C  T= MATRICE 3*3 DU CHANGEMENT DE REPERE
C
C
      II1=0
      DO 62 IBLOC=1,6
      I2=0
      DO 61 JBLOC=1,6
C
C   PRODUIT TRANSPOSEE(T)*A -> AUS
C
      DO 77 IC=1,3
      DO 35 J=1,3
      S=0.D0
      DO 36 IR=1,3
   36 S=S+T(IR,IC)*A(IR+II1,J+I2)
   35 AUS(IC,J)=S
   77 CONTINUE
C
C   PRODUIT AUS*T -> A
C
      DO 80 IR=1,3
      DO 79 J=1,3
      S=0.D0
      DO 78 I=1,3
   78 S=S+AUS(IR,I)*T(I,J)
   79 A(IR+II1,J+I2)=S
   80 CONTINUE
      I2=I2+3
   61 CONTINUE
      II1=II1+3
   62 CONTINUE
C
C   CHANGEMENT DE REPERE: GLOBAL -> NODAL
C   RECHERCHE DANS LE TABLEAU AXNOD DES TROIS
C   SOUSMATRICES DU CHANGEMENT DE REPERE
C
C (LXNOD=1) DANS LE CAS USUEL
C
      IF(LXNOD.EQ.1)GO TO 40
      II1=0
      DO 112 IN=1,3
      NOEUD=NONO(IN)
      IAX=(NOEUD-1)*9
C
C   PRODUIT TRANSPOSEE(AXNOD) * A -> A
C
      DO 127 IBLOC=1,2
      I2=0
      DO 126 JBLOC=1,6
      IA=IAX
      DO 125 IC=1,3
      DO 124 J=1,3
      S=0.D0
      DO 123 IR=1,3
      IND=IA+IR
      S=S+AXNOD(IND)*A(IR+II1,J+I2)
  123 CONTINUE
  124 AUS(IC,J)=S
      IA=IA+3
  125 CONTINUE
      DO 138 IC=1,3
      DO 138 J=1,3
  138 A(IC+II1,J+I2)=AUS(IC,J)
      I2=I2+3
  126 CONTINUE
      II1=II1+3
  127 CONTINUE
  112 CONTINUE
C
C   PRODUIT A * AXNOD -> A
C
      II4=0
      DO 134 INOD=1,3
      II3=0
      DO 133 IN=1,3
      II1=II4
      NOEUD=NONO(IN)
      IAX=(NOEUD-1)*9+1
      DO 132 IBLOC=1,2
      I2=II3
      DO 131 JBLOC=1,2
      DO 130 IR=1,3
      IA=IAX
      DO 129 J=1,3
      S=0.D0
      DO 128 I=1,3
      S=S+A(IR+II1,I+I2)*AXNOD(IA)
  128 IA=IA+1
  129 AUS(IR,J)=S
      DO 137 J=1,3
  137 A(IR+II1,J+I2)=AUS(IR,J)
  130 CONTINUE
      I2=I2+3
  131 CONTINUE
      II1=II1+3
  132 CONTINUE
      II3=II3+6
  133 CONTINUE
      II4=II4+6
  134 CONTINUE
   40 CONTINUE
C
C MISE DE LA RAIDEUR SOUS FORME STANDARD
C
      K=0
      DO 214 I=1,18
      DO 213 J=1,I
      K=K+1
  213 AE(K)=A(I,J)
  214 CONTINUE
      END
