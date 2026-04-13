      SUBROUTINE PR3R1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE PIEZOELECTRIQUE DE RIGIDITE
C  ---     PENTAEDRE R1 DROIT
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE : 1   EXPRIME DANS LE SYSTEME X,Y,Z
C                                101 EXPRIME DANS LE SYSTEME X,Y,Z 
C                                    MAIS AVEC PARTIE IMAGINAIRE
C                                2   A PASSER DANS UN AUTRE REPERE
C                                102 A PASSER DANS UN AUTRE REPERE
C                                    MAIS AVEC PARTIE IMAGINAIRE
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
C  PROGRAMMEUR  : TECHSONIC         TEL : 93 74 94 71 
C ...................................................................
C
      DOUBLE PRECISION AE,VOL,DELTA,DFINV,DFIDP,DP,S
      DOUBLE PRECISION D(9,24),C(9,9,2),DCD(24,24,2),CDU(9,24,2) 
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*)
      DIMENSION DP(3,6,6),DFINV(3,3,6)
      COMMON/THELA0/INDICM,INDICR,INDICF,INDICC,DELTA(6),
     +              DFIDP(3,6,6),NNNN(792)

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
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      IF (NOTEL.LT.100) THEN
         NMMAST = 300*NBREMO
      ELSE
        NMMAST = 300*NBREMO*2
      END IF
C
      NSTOC   = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NINDI   = 1
      IF (NOTEL.EQ.1) THEN 
         LVOL = 11*NBREMO
      ELSE IF (NOTEL.EQ.2) THEN
         LVOL = 45*NBREMO
      ELSE IF (NOTEL.EQ.101) THEN
         LVOL = 2*11*NBREMO*2
      ELSE IF (NOTEL.EQ.102) THEN
         LVOL = 45*2*NBREMO
      END IF
      RETURN

    2 CONTINUE

C  CALCUL DU DETERMINANT AUX 6 POINTS D INTEGRATION NUMERIQUE
C
      IF (INDICM) 3,3,4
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
      INDICM =1
    4 CONTINUE
C
C
C  CALCUL DE L INVERSE DE DF AUX 6 POINTS
C
      IF (INDICR) 5,5,8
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
      INDICR = 1
    8 CONTINUE
C 
C--- INITIALISATION A ZERO DE AE
      NNN = NMMAST/NBREMO 
      CALL AZEROD(1,1,NNN,AE)
      NNN2 = NNN / 2
C
C  MATRICE GENERALISEE D'ELASTICITE 
C  EN TENANT COMPTE DE LA PIEZOELECTRICITE
C
      CALL PDONVO(VOL,C(1,1,1),NOTEL)
      NIN3 = 1
      IF (NOTEL.EQ.101) THEN
         CALL PDONVO(VOL(12),C(1,1,2),NOTEL)
         NIN3 = 2
      ELSE IF (NOTEL.EQ.102) THEN
         CALL PDONVO(VOL(46),C(1,1,2),NOTEL)
         NIN3 = 2
      END IF
C
C---BOUCLE SUR LES POINTS D'INTEGRATION (SOMMETS)
      DO 15 IPI=1,6
C
C  MATRICE DES GRADIENTS DES FONCTIONS DE FORME
C  DANS LA BASE (U1,...,U6,V1,..,V6,W1,..,W6,PHIi i=1,6)
C
         CALL AZEROD(9,24,1,D)
         DO 10 J=1,6
            D(1,J)    = DFIDP(1,J,IPI)
            D(2,J+6)  = DFIDP(2,J,IPI)
            D(3,J+12) = DFIDP(3,J,IPI)
            D(4,J+6)  = DFIDP(3,J,IPI)
            D(4,J+12) = DFIDP(2,J,IPI)
            D(5,J)    = DFIDP(3,J,IPI)
            D(5,J+12) = DFIDP(1,J,IPI)
            D(6,J)    = DFIDP(2,J,IPI)
            D(6,J+6)  = DFIDP(1,J,IPI)
            D(7,J+18) = DFIDP(1,J,IPI)
            D(8,J+18) = DFIDP(2,J,IPI)
            D(9,J+18) = DFIDP(3,J,IPI)
 10      CONTINUE
C   PRODUIT DES MATRICES C et D
         DO 200 IND3 = 1,NIN3 
            CALL AB0D(9,9,24,C(1,1,IND3),D,CDU(1,1,IND3))
C
C  CALCUL DE LA MATRICE tD*C*D
C
           CALL TAB0D(24,9,24,D,CDU(1,1,IND3),DCD(1,1,IND3))
 200     CONTINUE
C
C
C  STOCKAGE DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE
C  ET REORGANISATION DANS LA BASE (Ui,Vi,Wi,PHIi) i=1,6
C
 
         IAE = 0
         J1  = 0
         DO 14 J=1,NNO
            DO 13 JDL=1,4
               J1 = J1 + 1
               J0 = (JDL-1)*NNO + J
               I1 = 0
               DO 12 I=1,NNO
                  DO 11 IDL=1,4
                     I1 = I1 + 1 
                     IF (I1.GT.J1) GOTO 100
                     I0 = (IDL-1)*NNO+I
                     IAE = IAE + 1
                     DO 210 IND3=1,NIN3
                        IAE1 = IAE + NNN2*(IND3-1)
                        AE(IAE1) = AE(IAE1)+ 
     +                   DCD(I0,J0,IND3)/(DELTA(IPI)*12.D0)
 210                 CONTINUE
 11               CONTINUE
 12            CONTINUE 
 100           CONTINUE
 13         CONTINUE
 14      CONTINUE
 15   CONTINUE

      RETURN
      END
