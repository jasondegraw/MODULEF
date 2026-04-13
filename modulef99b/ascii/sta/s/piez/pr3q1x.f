      SUBROUTINE PR3Q1X(NBPOLY,NPI,POIDS,POL,DPOL,VOL,NDSDE,X,Y,Z,
     +                  NOTELM,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP PR3Q1X :    CALCUL DE LA RAIDEUR ELEMENTAIRE DE L' HEXA PQ1D
C  ---------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NBPOLY  : NOMBRE DE POLYNOMES
C  NPI     : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C  POIDS   : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  POL     : POLYNOMES DE BASE AUX POINTS D' INTEGRATION
C  DPOL    : IDEM POUR LES DERIVEES
C  VOL     : TENSEUR  D' ELASTICITE DE L ELEMENT
C  NDSDE   : SOUS DOMAINE DE L' ELEMENT
C  X,Y,Z   : COORDONNEES DES NOEUDS DE L ELEMENT
C  NOTELM  :   1 DONNEES VOLUMIQUES DONNEES DANS LE REPERE X,Y,Z
C            101 DONNEES VOLUMIQUES DONNEES DANS LE REPERE X,Y,Z
C                AVEC PERTES
C              2 DONNEES VOLUMIQUES A CHANGER DE REPERE
C            102 DONNEES VOLUMIQUES A CHANGER DE REPERE
C  OUT :
C  ---
C  AE      : MATRICE ELEMENTAIRE DE RAIDEUR STOCKEE SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :    TECHSONIC 1994    TEL : 93 74 94 71
C  ..................................................................
      DIMENSION X(*),Y(*),Z(*),NOTELM(*),VOL(*)
      DOUBLE PRECISION POL(8,*),DPOL(3,8,*),AE(*),F1,F2,F3,DFM1,DELTA,
     +                 DP,POIDS(*),VOL,C(9,9,2),D(9,32),DCD(32,32,2),
     +                 T,CDU(9,32,2)
      COMMON/THELA0/INDICM,IN2,IN3,IN4,F1(9),F2(9),F3(9),
     +              DFM1(3,3,8),DP(3,8,8),DELTA(8),NXX(422)
C
      
      IF ( INDICM.LE.0 ) THEN
          CALL P13Q1D(NBPOLY,NPI,POL,DPOL,X,Y,Z)
          INDICM = 1
      END IF
C
      MOTEL = NOTELM(1)
      IF ( MOTEL.LT.100) THEN
         NNN  = 528
      ELSE
         NNN  = 528*2
      END IF   
      NNN2 = NNN / 2
C
C  MATRICE GENERALISEE D'ELASTICITE
C  EN TENANT COMPTE DE LA PIEZOELECTRICITE
C
C  AFFECTATION DES COEFFICIENTS D'ELASTICITE ET DE PIEZO
      CALL PDONVO(VOL,C(1,1,1),MOTEL)
      NIN3 = 1
      IF (MOTEL.EQ.101) THEN
         CALL PDONVO(VOL(12),C(1,1,2),MOTEL)
         NIN3 = 2
      ELSE IF (MOTEL.EQ.102) THEN
         CALL PDONVO(VOL(46),C(1,1,2),MOTEL)
         NIN3 = 2
      END IF     
C
C-- INITIALISATION A ZERO DE AE
      CALL AZEROD(1,1,NNN,AE)
C
C-- BOUCLE SUR LES POINTS D'INTEGRATION
      DO 25 L=1,NPI
         T = POIDS(L) / DELTA(L)
C
C  MATRICE DES GRADIENTS DES FONCTIONS DE FORME
C  DANS LA BASE  (U1,...,U8,V1,..,V8,W1,..,W8,PHIi i=1,8)
C
         CALL AZEROD(9,32,1,D)
         DO 4 J=1,8
            D(1,J)    = DP(1,J,L)
            D(2,J+8)  = DP(2,J,L)
            D(3,J+16) = DP(3,J,L)
            D(4,J+8)  = DP(3,J,L)
            D(4,J+16) = DP(2,J,L)
            D(5,J)    = DP(3,J,L)
            D(5,J+16) = DP(1,J,L)
            D(6,J)    = DP(2,J,L)
            D(6,J+8)  = DP(1,J,L)
            D(7,J+24) = DP(1,J,L)
            D(8,J+24) = DP(2,J,L)
            D(9,J+24) = DP(3,J,L)
 4       CONTINUE
C
C-- CALCUL DE CD
         DO 1000 IND3 = 1,NIN3 
            CALL AB0D(9,9,32,C(1,1,IND3),D,CDU(1,1,IND3))
C
C-- CALCUL DE tD*C*D 
            CALL TAB0D(32,9,32,D,CDU(1,1,IND3),DCD(1,1,IND3))
 1000    CONTINUE 
C

C  STOCKAGE DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE
C  ET REORGANISATION DANS LA BASE (Ui,Vi,Wi,PHIi) i=1,8
C
         NNO = 8
         IAE = 0
         J1  = 0
         DO 8 J=1,NNO
            DO 7 JDL=1,4
               J1 = J1 + 1
               J0 = (JDL-1)*NNO + J
               I1 = 0
               DO 6 I=1,NNO
                  DO 5 IDL=1,4
                     I1 = I1 + 1
                     IF (I1.GT.J1) GOTO 100
                     I0 = (IDL-1)*NNO+I
                     IAE = IAE + 1
                     DO 2000 IND3 = 1,NIN3
                        IAE1 = IAE + NNN2*(IND3-1)
                        AE(IAE1) = AE(IAE1) + DCD(I0,J0,IND3)*T
 2000                CONTINUE
 5                CONTINUE 
 6             CONTINUE 
 100           CONTINUE
 7          CONTINUE 
 8       CONTINUE 
 25    CONTINUE
       RETURN
       END
