      SUBROUTINE ERIR1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE VISCOELASTIQUE DE RIGIDITE
C  ---     PENTAEDRE R1 DROIT :  PENT VR1D
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE : -2 (ANI*) -1 (ORTHO*) 1 (ISO*)
C             INUTILISE POUR LE MOMENT
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE . ( 1 SYMETRIQUE , 0 DIAGONALE )
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C   LVOL    : SA LONGUEUR
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE     : MATRICE DE RIGIDITE . SYMETRIQUE
C            STOCKEE DE HAUT EN BAS ET DE GAUCHE VERS LA DROITE
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : TECHSONIC 1993
C ...................................................................
C
      DOUBLE PRECISION AE,VOL,DELTA,DFINV,DFIDP,DP(3,6,6),S
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*)
      DOUBLE PRECISION KV(18,18),D(6,18),CD(6,18),BPU(6,18)
      DOUBLE PRECISION KE(6,4,6,4),C(6,6),KP
      COMMON/THELA0/INDICV,INDICR,IN3,INDICP,DELTA(6),DFINV(3,3,6),
     +              DFIDP(3,6,6),NXZ(684)
      DOUBLE PRECISION XX(3,3)
      DATA XX/.6666666667D0,-.3333333333D0,-.3333333333D0,
     +       -.3333333333D0, .6666666667D0,-.3333333333D0,
     +       -.3333333333D0,-.3333333333D0, .6666666667D0/
      DATA DP/ -1.D0, -1.D0, -1.D0, 1.D0, 3*0.D0, 1.D0, 3*0.D0, 1.D0,
     +         6*0.D0, -1.D0, -1.D0, 0.D0, 1.D0, 0.D0, -1.D0, 0.D0,
     +         1.D0, 6*0.D0, 1.D0, 3*0.D0, -1.D0, -1.D0, 0.D0, 1.D0,
     +         3*0.D0, 1.D0, -1.D0,8*0.D0, 1.D0, 2*0.D0, -1.D0,6*0.D0
     +        , -1.D0, -1.D0, 1.D0, 1.D0, 3*0.D0, 1.D0,6*0.D0, -1.D0,
     +        3*0.D0,-1.D0,-1.D0, 0.D0, 1.D0, 0.D0, 1.D0, 0.D0, 1.D0
     +         ,9*0.D0, -1.D0, -1.D0, -1.D0, 0.D0, 1.D0,3*0.D0, 1.D0,
     +         1.D0/
C   NNO = NB DE NOEUDS PAR ELEMENT
      NNO = 6
C
      NTYTA   = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  =300*NBREMO
      NSTOC   = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NINDI   = 1
      LVOL    = 2*NBREMO
      RETURN
    2 CONTINUE

C  CALCUL DU DETERMINANT AUX 6 POINTS D INTEGRATION NUMERIQUE
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(1))
C
      IND5 =5
      IND6 =2
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(2))
C
C
      IND5 =6
      IND6 =3
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(3))
C
      IND1 =5
      IND2 =4
      IND3 =6
      IND4 =4
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(4))
C
      IND5 =5
      IND6 =2
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(5))
C
C
      IND5 =6
      IND6 =3
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(6))
      INDICV =1
    4 CONTINUE
C
C
C  CALCUL DE L INVERSE DE DF AUX 6 POINTS
C
      IF (INDICP) 5,5,8
    5 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,1))
C
      IND5 =5
      IND6 =2
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,2))
C
      IND5 =6
      IND6 =3
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,3))
C
      IND1 =5
      IND2 =4
      IND3 =6
      IND4 =4
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,4))
C
C
      IND5 =5
      IND6 =2
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,5))
C
      IND5 =6
      IND6 =3
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,6))
C
C  CALCUL DE DFINV*DP AUX 6 POINTS D INTEGRATION NUMERIQUE
C
      DO 7 K=1,6
         DO 7 I=1,3
            DO 7 J=1,6
               S = 0.D0
               DO 6 L=1,3
                  S = S + DFINV(I,L,K) * DP(L,J,K)
    6          CONTINUE
               DFIDP(I,J,K) = S
    7 CONTINUE
      INDICP = 1
    8 CONTINUE


C---AFFECTATION DE C(6,6) TELLE QUE : MU*EIJ*EJI = <U> T[D] [C] [D] {U}
      CALL AZEROD(1,6,6,C)
      DO 9 I=1,3
            C(I,I) = VOL(2)
            C(I+3,I+3) = 2.D0 * VOL(2)
 9    CONTINUE
      CALL AZEROD(1,24,24,KE)
C---BOUCLE SUR LES POINTS D'INTEGRATION (SOMMETS)
      DO 20 IPI=1,6
C MATRICE INTERVENANT SUR LES U : MU*EIJ*EJI
C  CALCUL DE D(6,6*3) TELLE QUE
C        {EIJ} = {E11,E22,E33,2E23,2E13,2E12} = D * { U1,V1,W1, U2,...}
         CALL AZEROD(1,6,18,D)
         DO 12 IL=1,3
            DO 11 IN=1,6
               DO 10 IDL=1,3
                  D(IL,(IN-1)*3+IDL) = XX(IL,IDL) * DFIDP(IDL,IN,IPI)  
 10            CONTINUE
 11         CONTINUE
 12      CONTINUE
         DO 13 IN=1,6
               D(4,(IN-1)*3+2) = DFIDP(3,IN,IPI)
               D(4,(IN-1)*3+3) = DFIDP(2,IN,IPI)
               D(5,(IN-1)*3+1) = DFIDP(3,IN,IPI)
               D(5,(IN-1)*3+3) = DFIDP(1,IN,IPI)
               D(6,(IN-1)*3+1) = DFIDP(2,IN,IPI)
               D(6,(IN-1)*3+2) = DFIDP(1,IN,IPI)
 13      CONTINUE
C  STOCKAGE DE LA MATRICE INTERMEDIAIRE C*D
         CALL AB0D(6,6,18,C,D,CD)
C  STOCKAGE DE LA MATRICE TD*C*D
         CALL TAB0D(18,6,18,D,CD,KV)
         DO 15 I=1,18
           DO 14 J=1,18
              KV(I,J) = KV(I,J) / (DELTA(IPI)*12.D0)
 14        CONTINUE
 15      CONTINUE


C MATRICE INTERMEDIAIRE STOCKEE SOUS FORME PLEINE
         I0 = 0
         DO 19  IN=1,6
           DO 18 IDL=1,3
             I0 = I0 + 1
             J0 = 0
             DO 17 JN=1,6
               DO 16 JDL=1,3
                  J0 = J0 + 1
                  KE(IN,IDL,JN,JDL) = KE(IN,IDL,JN,JDL) + KV(I0,J0)
 16            CONTINUE
 17          CONTINUE
 18        CONTINUE
 19      CONTINUE
 
 20   CONTINUE

C MATRICE INTERVENANT SUR LES P,U  RMQ: P EN MPA
      DO 23 IL=1,6
         II = 0
         DO 22 IN=1,6
            DO 21 ID=1,3
               II = II + 1
               BPU(IL,II) = - DFIDP(ID,IN,IL) / 12.D-06
 21         CONTINUE
 22      CONTINUE
 23   CONTINUE
      I0 = 0
      DO 28 IN=1,6
         DO 25 IDL=1,3
            I0 = I0 + 1
            DO 24 JN=1,6
               KE(IN,IDL,JN,4) = BPU(JN,I0)
 24         CONTINUE
 25      CONTINUE
         J0 = 0
         DO 27 JN=1,6
            DO 26 JDL=1,3
               J0 = J0 + 1
               KE(IN,4,JN,JDL) = BPU(IN,J0)
 26         CONTINUE
 27      CONTINUE
 28   CONTINUE 



C MATRICE INTERVENANT SUR LES DIV(U) : ADU(I,I) = ADU
C      ADU = (LAMBDA+2.D0/3.D0*MU) * DELTA / .12D+02
C MATRICE INTERVENANT SUR LES P,DIV(U) : APT(I,I) = APT
C      APT = DELTA / .12D+02
C CONDENSATION DES DIV(U) : KP=-APT*ADU-1*TAPT  KP(I,I)=APT*APT/ADU
      KP = - 1.E12 / 12.D+02 / (VOL(1)+2.D0/3.D0*VOL(2))
      DO 29 IN=1,6
         KE(IN,4,IN,4) = KP * DELTA(IN)
 29   CONTINUE 

C
      IAE = 0
      J1  = 0
      DO 33 JN=1,6
         DO 32 JDL=1,4
            J1 = J1 + 1
            I1 = 0
            DO 31 IN=1,6
                 DO 30 IDL=1,4
                    I1 = I1 + 1
                    IF (I1.GT.J1) GOTO 100
                    IAE = IAE + 1
                    AE(IAE) = KE(IN,IDL,JN,JDL)
 30              CONTINUE 
 31         CONTINUE
 100        CONTINUE
 32      CONTINUE 
 33   CONTINUE 

      END
