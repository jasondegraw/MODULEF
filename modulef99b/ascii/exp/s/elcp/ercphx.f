      SUBROUTINE ERCPHX(NP,X,Y,Z,SUR,HIJ1,HIJ4,HIJ2,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE RIGIDITE POUR L'ELEMENT DE PLAQUE
C  ---   TRIACPH1. COUPLAGE DE L'ELEMENT DE MEMBRANE TRIA2P3D ET
C        DE L'ELEMENT DE PLAQUE TRIACLTR
C  PARAMETRES D'ENTREE:
C   NP      : NOMBRE DE POINTS DE L ELEMENT
C   X,Y,Z   : COORDONNEES DES SOMMETS DE L'ELEMENT
C   SUR     : CAS ISOTROPE:SUR(1)=MODULE DE YOUNG
C                        SUR(2)=COFFICIENT DE POISSON
C                        SUR(3)=EPAISSEUR
C                        SUR(4)=0. CONTRAINTES GLOBALES
C                        SUR(4)=1. CONTRAINTES LOCALES
C             CAS ANISOTROPE: PAS ENCORE PROGRAMME
C   HIJ1,2,4: VALEURS DES POLYNOMES DE BASE DE 2P3D
C                   AUX POINTS D INTEGRATION
C  PARAMETRES RESULTATS:
C   AE    : MATRICE DE RIGIDITE DE L'ELEMENT. SEULE LA PARTIE SUPERIEURE
C           DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE EST STOCKEE.
C           A(27,27) DONNE AE(378)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: S. FAYOLLE                    INRIA    1986
C ....................................................................
      DOUBLE PRECISION X21,X31,Y21,Y31,X32,Y32,DELTA,T,YOUNG,POISON,
     +                 EPAISS,S,VMU,ALPHA,AREA,B1,B2,A1,A2,A3,A4,SOM1,
     +                 HIJ1(45),HIJ2(9,9),HIJ4(45),A(27,27),B(45),
     +                 TAUX(18,18),TAUX1(9,9),AA(9,9)
      DOUBLE PRECISION SUR,AE
      DIMENSION AE(*),SUR(*),X(*),Y(*),Z(*),T(3,3),IP(18)
      COMMON/THELA0/INDICV,INDICS,INDICE,INDICP,X21,Y21,X31,Y31,DELTA,
     +              SOL(30,9),X32,Y32,AA,T,CSI(3),ETA1(3),NW1(550)
      EQUIVALENCE (B(1),TAUX1(1,1))
      DATA IP/1,2,3,10,11,12,4,5,6,13,14,15,7,8,9,16,17,18/
C
      IF(INDICS) 8,8,9
    8 CALL LOCALE(X,Y,Z,T,CSI,ETA1)
      X21    = CSI(2) - CSI(1)
      Y21    = ETA1(2) - ETA1(1)
      X31    = CSI(3) - CSI(1)
      Y31    = ETA1(3) - ETA1(1)
      X32    = CSI(3) - CSI(2)
      Y32    = ETA1(3) - ETA1(2)
      DELTA  = X21*Y31 - X31*Y21
      CALL FBASE(CSI,ETA1)
      INDICS = 1
    9 CONTINUE
      IF(INDICE) 10,10,11
C
   10 CALL AZEROD(9,9,1,AA)
C
      AA(1,1)=1.D0
      AA(4,4)=1.D0
      AA(7,7)=1.D0
      AA(2,2)=X21
      AA(3,2)=X31
      AA(2,3)=Y21
      AA(3,3)=Y31
      AA(5,5)=X32
      AA(6,5)=-X21
      AA(5,6)=Y32
      AA(6,6)=-Y21
      AA(8,8)=-X31
      AA(9,8)=-AA(5,5)
      AA(8,9)=-Y31
      AA(9,9)=-AA(5,6)
      INDICE = 1
C
C   CALCUL DE LA MATRICE DE MEMBRANE
C
   11 CALL AZEROD(27,27,1,A)
      YOUNG  = SUR(1)
      POISON = SUR(2)
      EPAISS = SUR(3)
      SOM1=1.D0+POISON
      VMU=YOUNG*EPAISS/(2.D0*SOM1)
      ALPHA=YOUNG*EPAISS*POISON/(1.D0-(POISON*POISON))
      B1=(ALPHA+2.D0*VMU)/DELTA
      B2=VMU/DELTA
      A1= B1*Y31*Y31+B2*X31*X31
      A2=-B1*Y21*Y31-B2*X21*X31
      A4= B1*Y21*Y21+B2*X21*X21
      K=2
      GO TO 14
   12 A1= B1*X31*X31+B2*Y31*Y31
      A2=-B1*X21*X31-B2*Y21*Y31
      A4= B1*X21*X21+B2*Y21*Y21
      K=3
      GO TO 14
   13 B1=ALPHA/DELTA
      B2=VMU/DELTA
      A1=-(B1+B2)*X31*Y31
      A2= B1*X31*Y21+B2*X21*Y31
      A3= B1*X21*Y31+B2*X31*Y21
      A4=-(B1+B2)*X21*Y21
      GO TO 15
C
   14 N1=0
      DO 17 J=1,9
        DO 16 I=1,J
        N1=N1+1
        B(N1)=A1*HIJ1(N1)+A2*(HIJ2(I,J)+HIJ2(J,I))+A4*HIJ4(N1)
   16   CONTINUE
   17 CONTINUE
C
      CALL TABA0D(9,9,AA,B,AE)
C
      N1=0
      DO 19 J=1,9
        DO 18 I=1,J
        N1=N1+1
        IF(K.EQ.3) GO TO 20
        TAUX(I,J)=AE(N1)
        TAUX(J,I)=AE(N1)
        GO TO 18
   20   I1=I+9
        I2=J+9
        TAUX(I1,I2)=AE(N1)
        TAUX(I2,I1)=AE(N1)
   18   CONTINUE
   19 CONTINUE
      IF(K.EQ.2) GO TO 12
      IF(K.EQ.3) GO TO 13
C
   15 N1=0
      DO 22 J=1,9
        DO 21 I=1,J
        N1=N1+1
        TAUX1(I,J)=A1*HIJ1(N1)+A2*HIJ2(I,J)+A3*HIJ2(J,I)+A4*HIJ4(N1)
   21   CONTINUE
   22 CONTINUE
      N1=0
      DO 24 I=2,9
      N1=N1+1
      I1=I-1
        DO 23 J=1,I1
        N1=N1+1
        TAUX1(I,J)=A1*HIJ1(N1)+A2*HIJ2(I,J)+A3*HIJ2(J,I)+A4*HIJ4(N1)
   23   CONTINUE
   24 CONTINUE
C
      CALL TABA6D(9,9,AA,TAUX1,AE(1))
C
      N1=0
      DO 26 I=1,9
      DO 25 J=10,18
        N1=N1+1
        TAUX(I,J)=AE(N1)
   25   CONTINUE
   26 CONTINUE
      N1=0
      DO 28 J=1,9
      DO 27 I=10,18
        N1=N1+1
        TAUX(I,J)=AE(N1)
   27   CONTINUE
   28 CONTINUE
C
      N1=0
      DO 30 J=1,18
        DO 29 I=1,J
        N1=N1+1
        AE(N1)=TAUX(IP(I),IP(J))
   29   CONTINUE
   30 CONTINUE
C
      K=0
      DO 32 I=1,18
        DO 31 J=1,I
        K=K+1
        A(I,J)= AE(K)
        A(J,I)= AE(K)
   31   CONTINUE
   32 CONTINUE
C
C  CALCUL DE LA MATRICE DE PLAQUE
C
      CALL MRIGID(AE,CSI,ETA1,POISON)
      AREA=DELTA/18.D0
      ALPHA=YOUNG*EPAISS*EPAISS*EPAISS/(12.D0*(1.D0-POISON*POISON))
      DO 33 I=1,45
      AE(I)=AE(I)*ALPHA*AREA
   33 CONTINUE
      K1=18
      K2=18
      K=0
      DO 35 I=1,9
        DO 34 J=1,I
        K=K+1
        A(K1+I,K2+J)=AE(K)
        A(K2+J,K1+I)=AE(K)
   34   CONTINUE
   35 CONTINUE
C
C   A(27,27): MATRICE DE PLAQUE
C   A(I,J), (J=1,18,  I=1,18) CONTIENT LA MATRICE DE MEMBRANE
C
C   A(I,J), (J=19,27, I=19,27) CONTIENT LA MATRICE DE FLEXION
C
C   RE-AMENAGEMENT DE A(27,27): MATRICE DE PLAQUE
C
C   LIGNES ET COLONNES  1 @ 9  CORRESPONDENT AU D D L DU NOEUD 1
C
C   LIGNES ET COLONNES  10 @ 18  CORRESPONDENT AU D D L DU NOEUD 2
C
C   LIGNES ET COLONNES  19 @ 27 CORRESPONDENT AU D D L DU NOEUD 3
C
C
      IOPT=1
      CALL SCRICB(A,27,27,IOPT)
C
C  CHANGEMENT DE REPERE: LOCAL -> GLOBAL
C
      DO 36 I=1,9
        DO 36 J=1,9
   36   TAUX(I,J)=0.D0
      TAUX(1,1)=T(1,1)
      TAUX(1,4)=T(1,2)
      TAUX(1,7)=T(1,3)
      TAUX(2,2)=T(1,1)
      TAUX(2,3)=T(1,2)
      TAUX(3,2)=T(2,1)
      TAUX(3,3)=T(2,2)
      TAUX(4,1)=T(2,1)
      TAUX(4,4)=T(2,2)
      TAUX(4,7)=T(2,3)
      TAUX(5,5)=T(1,1)
      TAUX(5,6)=T(1,2)
      TAUX(6,5)=T(2,1)
      TAUX(6,6)=T(2,2)
      TAUX(7,1)=T(3,1)
      TAUX(7,4)=T(3,2)
      TAUX(7,7)=T(3,3)
      TAUX(8,8)=T(1,1)
      TAUX(8,9)=T(1,2)
      TAUX(9,8)=T(2,1)
      TAUX(9,9)=T(2,2)
      II1=0
      DO 38 IBLOC=1,3
      I2=0
        DO 37 JBLOC=1,3
C
C   PRODUIT TRANSPOSEE(TAUX)*A -> TAUX1
C
          DO 41 IC=1,9
            DO 40 J=1,9
            S=0.D0
              DO 39 IR=1,9
   39         S=S+TAUX(IR,IC)*A(IR+II1,J+I2)
   40       TAUX1(IC,J)=S
   41     CONTINUE
C
C   PRODUIT TAUX1*TAUX -> A
C
          DO 44 IR=1,9
            DO 43 J=1,9
            S=0.D0
              DO 42 I=1,9
   42         S=S+TAUX1(IR,I)*TAUX(I,J)
   43       A(IR+II1,J+I2)=S
   44     CONTINUE
        I2=I2+9
   37   CONTINUE
      II1=II1+9
   38 CONTINUE
C
C MISE DE LA RAIDEUR SOUS FORME STANDARD
C
      K=0
      DO 46 I=1,27
        DO 45 J=1,I
        K=K+1
   45   AE(K)=A(I,J)
   46 CONTINUE
      END
