      SUBROUTINE ERIP1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE DE RIGIDITE
C  ---     TETRAEDRE P1 DROIT CAS VISCOELASTIQUE 'TETR VP1D'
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
C              (LAMBDA ET MU)
C   LVOL    : SA LONGUEUR
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE     : MATRICE DE RIGIDITE . SYMETRIQUE
C            STOCKEE DE HAUT EN BAS ET DE GAUCHE VERS LA DROITE
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ...................................................................
C
      DOUBLE PRECISION AE,VOL,DELTA,DFINV,DFIDP,S,DP
      DOUBLE PRECISION D,C(6,6),CD,KV(12,12),LAMBDA,MU
      DOUBLE PRECISION BPU(4,12),KP,KE(4,4,4,4)
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*)
      DIMENSION DP(3,4)
      COMMON/THELA0/INDICV,INDICR,IN3,INDICP,DELTA,DFINV(3,3),
     +              DFIDP(3,4),D(6,12),CD(6,12),NXZ(688)
      DOUBLE PRECISION XX(3,3)
      DATA XX/.6666666667D0,-.3333333333D0,-.3333333333D0,
     +       -.3333333333D0, .6666666667D0,-.3333333333D0,
     +       -.3333333333D0,-.3333333333D0, .6666666667D0/
      DATA DP/-1.D0 ,-1.D0 ,-1.D0 , 1.D0,3*0.D0,1.D0,3*0.D0,1.D0/

C
      NTYTA   = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  = 136 * NBREMO
      NSTOC   = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NINDI   = 1
      LVOL    = 2 * NBREMO
      RETURN
    2 CONTINUE
C
C  CALCUL DU DETERMINANT
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
C
      INDICV =1
    4 CONTINUE
C
C  CALCUL DE L INVERSE DE DF
C
      IF (INDICP) 5,5,8
    5 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1))
C
C  CALCUL DE DFINV*DP
C
      DO 7 I=1,3
         DO 7 J=1,4
            S = 0.D0
            DO 6 L=1,3
               S = S + DFINV(I,L) * DP(L,J)
    6       CONTINUE
         DFIDP(I,J) = S
    7 CONTINUE
      INDICP = 1
  8   CONTINUE

C---CALCUL DES MATRICES
      LAMBDA = VOL(1)
      MU     = VOL(2)

      IF (INDICR.NE.1) THEN
C MATRICE INTERVENANT SUR LES U : MU*EIJ*EJI
C  CALCUL DE D(6,4*3) TELLE QUE   
C        {EIJ} = {E11,E22,E33,2E23,2E13,2E12} = D * { U1,V1,W1, U2,...}
        CALL AZEROD(1,6,12,D)
        DO 11 IL=1,3
         DO 10 IN=1,4
            DO 9 IDL=1,3
               D(IL,(IN-1)*3+IDL) = XX(IL,IDL) * DFIDP(IDL,IN)
 9          CONTINUE
 10      CONTINUE
 11     CONTINUE
        DO 12 IN=1,4
         D(4,(IN-1)*3+2) = DFIDP(3,IN)
         D(4,(IN-1)*3+3) = DFIDP(2,IN)
         D(5,(IN-1)*3+1) = DFIDP(3,IN)
         D(5,(IN-1)*3+3) = DFIDP(1,IN)
         D(6,(IN-1)*3+1) = DFIDP(2,IN)
         D(6,(IN-1)*3+2) = DFIDP(1,IN)
 12     CONTINUE
C  AFFECTATION DE C(6,6) TELLE QUE
C     MU*EIJ*EJI = <U> T[D] [C] [D] {U}
        CALL AZEROD(1,6,6,C)
        DO 13 I=1,3
         C(I,I) = MU
         C(I+3,I+3) = 2.D0*MU
 13     CONTINUE
C  STOCKAGE DE LA MATRICE INTERMEDIAIRE C*D
        CALL AB0D(6,6,12,C,D,CD)
        INDICR = 1
      END IF
C  STOCKAGE DE LA MATRICE TD*C*D
C
      CALL TAB0D(12,6,12,D,CD,KV)
      DO 15 I=1,12
         DO 14 J=1,12
            KV(I,J) = KV(I,J) / (DELTA*6.D0)
 14      CONTINUE
 15   CONTINUE

C MATRICE INTERVENANT SUR LES P,U  RMQ: P EN MPA
      DO 18 IL=1,4
         II = 0
         DO 17 IN=1,4
           DO 16 ID=1,3
            II = II + 1
            BPU(IL,II) = - DFIDP(ID,IN) / 24.D-06
 16        CONTINUE
 17      CONTINUE
 18   CONTINUE

C MATRICE INTERVENANT SUR LES DIV(U) : ADU(I,I) = ADU
C      ADU = (LAMBDA+2.D0/3.D0*MU) * DELTA / .24D+02
C MATRICE INTERVENANT SUR LES P,DIV(U) : APT(I,I) = APT
C      APT = DELTA / .24D+02
C CONDENSATION DES DIV(U) : KP=-APT*ADU-1*TAPT  KP(I,I)=APT*APT/ADU
      KP = - DELTA / 24.D+02 / (LAMBDA+2.D0/3.D0*MU) * 1.E12

C MATRICE INTERMEDIAIRE STOCKEE SOUS FORME PLEINE
      I0 = 0
      DO  24 IN=1,4
         DO 21 IDL=1,3
            I0 = I0 + 1
            J0 = 0
            DO 20 JN=1,4
               DO 19 JDL=1,3
                  J0 = J0 + 1
                  KE(IN,IDL,JN,JDL) = KV(I0,J0)
 19            CONTINUE
               KE(IN,IDL,JN,4) = BPU(JN,I0)
 20         CONTINUE
 21      CONTINUE
         J0 = 0
         DO 23 JN=1,4
            DO 22 JDL=1,3
               J0 = J0 + 1
               KE(IN,4,JN,JDL) = BPU(IN,J0)
 22         CONTINUE
 23      CONTINUE
         KE(IN,4,IN,4) = KP
 24   CONTINUE  
C
C
C  STOCKAGE DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE
C  ET REORGANISATION DANS LA BASE (UI,VI,WI,PI) I=1,4
C
      IAE = 0
      J1  = 0
      DO 28 JN=1,4
         DO 27 JDL=1,4
            J1 = J1 + 1
            I1 = 0
            DO 26 IN=1,4
                 DO 25 IDL=1,4
                    I1 = I1 + 1 
                    IF (I1.GT.J1) GOTO 100
                    IAE = IAE + 1
                    AE(IAE) = KE(IN,IDL,JN,JDL)
 25              CONTINUE
 26         CONTINUE
 100        CONTINUE
 27      CONTINUE
 28   CONTINUE
     
      RETURN
      END
