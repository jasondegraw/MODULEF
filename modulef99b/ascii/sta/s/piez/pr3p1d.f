      SUBROUTINE PR3P1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE PIEZOELECTRIQUE DE RIGIDITE
C  ---     TETRAEDRE P1 DROIT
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
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : TECHSONIC             TEL : 93 74 94 71 
C ...................................................................
      DOUBLE PRECISION AE,VOL,DELTA,DFINV,DFIDP,DP,S
      DOUBLE PRECISION D(9,16),C(9,9,2),DCD(16,16,2),CDU 
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*)
      DIMENSION DP(3,4)
      COMMON/THELA0/INDICM,INDICR,INDICF,INDICC,
     +              DELTA,DFINV(3,3),DFIDP(3,4),CDU(9,16,2),
     +              NIN3,NXZ(399)
      DATA DP/-1.D0 ,-1.D0 ,-1.D0 , 1.D0,3*0.D0,1.D0,3*0.D0,1.D0/

C
      NTYTA   = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      
      IF (NOTEL.LT.100) THEN
         NMMAST = 136*NBREMO
      ELSE 
         NMMAST = 136*NBREMO*2
      END IF

      NSTOC   = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NINDI   = 1
      IF (NOTEL.EQ.1) THEN
         LVOL  = 11*NBREMO
      ELSE IF (NOTEL.EQ.2) THEN
         LVOL  = 45*NBREMO
      ELSE IF (NOTEL.EQ.101) THEN
         LVOL  = 2*11*NBREMO
      ELSE IF (NOTEL.EQ.102) THEN
         LVOL  = 45*2*NBREMO
      END IF

      RETURN
    2 CONTINUE
C
C  CALCUL DU DETERMINANT
C
      IF (INDICM) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
C
      INDICM =1
    4 CONTINUE
C
C  CALCUL DE L INVERSE DE DF
C
      IF (INDICR) 5,5,8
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
      INDICR = 1
  8   CONTINUE
 

C  MATRICE DES GRADIENTS DES FONCTIONS DE FORME
C  DANS LA BASE (U1,U2,U3,U4,V1,V2,V3,V4,W1,W2,W3,W4,PHIi i=1,4)
 
      IF (INDICC.LE.0) THEN

         CALL AZEROD(9,16,1,D)
         DO 9 J=1,4
           D(1,J)    = DFIDP(1,J)
           D(2,J+4)  = DFIDP(2,J)
           D(3,J+8)  = DFIDP(3,J)
           D(4,J+4)  = DFIDP(3,J)
           D(4,J+8)  = DFIDP(2,J)
           D(5,J)    = DFIDP(3,J)
           D(5,J+8)  = DFIDP(1,J)
           D(6,J)    = DFIDP(2,J)
           D(6,J+4)  = DFIDP(1,J)
           D(7,J+12) = DFIDP(1,J)
           D(8,J+12) = DFIDP(2,J)
           D(9,J+12) = DFIDP(3,J)
 9       CONTINUE

C  MATRICE GENERALISEE D'ELASTICITE 
C  EN TENANT COMPTE DE LA PIEZOELECTRICITE
 
         CALL PDONVO(VOL,C(1,1,1),NOTEL)
         NIN3 = 1
         IF (NOTEL.EQ.101) THEN
            CALL PDONVO(VOL(12),C(1,1,2),NOTEL)
            NIN3 = 2
         ELSE IF (NOTEL.EQ.102) THEN
            CALL PDONVO(VOL(46),C(1,1,2),NOTEL)
            NIN3 = 2
         END IF

         DO 200 IND3 = 1,NIN3

C  STOCKAGE DE LA MATRICE INTERMEDIAIRE C*D
           CALL AB0D(9,9,16,C(1,1,IND3),D,CDU(1,1,IND3))
 
C  STOCKAGE DE LA MATRICE tD*C*D
           CALL TAB0D(16,9,16,D,CDU(1,1,IND3),DCD(1,1,IND3))
 200     CONTINUE

         INDICC = 1
      END IF 

C  INITIALISATION A ZERO DE AE
         NNN = NMMAST/NBREMO
         CALL AZEROD(1,1,NNN,AE)
         NNN2 = NNN / 2
 
C  STOCKAGE DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE
C  ET REORGANISATION DANS LA BASE (Ui,Vi,Wi,PHIi) i=1,4
 
      IAE  = 0
      J1  = 0
      DO 13 J=1,4
         DO 12 JDL=1,4
            J1 = J1 + 1
            J0 = (JDL-1)*4 + J
            I1 = 0
            DO 11 I=1,4
               DO 10 IDL=1,4
                  I1 = I1 + 1 
                  IF (I1.GT.J1) GOTO 100
                  I0 = (IDL-1)*4 + I
                  IAE = IAE + 1
                  DO 210 IND3 = 1,NIN3
                     IAE1 = IAE + NNN2*(IND3-1)
                     AE(IAE1) =DCD(I0,J0,IND3)/(DELTA*6.D0)
 210              CONTINUE
 10            CONTINUE
 11         CONTINUE
 100        CONTINUE
 12      CONTINUE
 13   CONTINUE

      RETURN
      END
