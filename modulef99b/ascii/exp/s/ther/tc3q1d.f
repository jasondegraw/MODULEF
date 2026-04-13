      SUBROUTINE TC3Q1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,NOREF,IFL1,IFL2,FL3)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. TC3Q1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU FLUX ELEMENTAIRE
C  ---     HEXAEDRE Q1 DROIT
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE : <0 ANISOTROPE . >0 ISOTROPE .
C   NMMAST  : LONGUEUR DU TABLEAU AE ( IFL1 + IFL2 + FL3 )
C   NTYTA   :  TYPE DU TABLEAU FL3
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOL     : TABLEAU DES DONNEES VOLUMIQUES PHYSIQUES
C   LVOL    : SA LONGUEUR
C   NOREF   : TABLEAU DES NUMEROS DE REFERENCE DES FACES
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   IFL1    : TABLEAU DESCRIPTIF DES TABLEAUX IFL2 ET FL3
C   IFL2    : TABLEAU DESCRIPTIF DES FACES  REFERENCEES DE L ELEMENT
C   FL3     : TABLEAU FLUX ELEMENTAIRE
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C ...................................................................
C
      DIMENSION X(*),Y(*),Z(*),VOL(*),NOREF(*),NOTEL(*)
      DIMENSION DP(3,8,8),CODI(3,6),IFL1(*),IFL2(*),FL3(*),IFA(24)
      COMMON/THELA0/INDICV,INDICS,INDICP,IN4,DELTA(8),DESUR(24),
     +              TH(3,3),DFINV(3,3,8),THDFIN(3,8,8),
     +              DFIDP(3,8,8),NXZ(523)
      DATA DP/ -1., -1., -1., 1., 6*0., 1., 3*0., 1., 9*0.,
     +         -1., 2*0., 1., -1., -1., 0., 1., 9*0., 1., 6*0.,
     +         4*0., -1., 0., 1., 1., -1., -1., 10*0., 1., 3*0.,
     +         0., -1., 4*0., 1., 2*0., -1., 1., -1., 11*0., 1.,
     +         2*0., -1., 9*0., -1., -1., 1., 1., 6*0., 1., 0.,
     +         5*0., -1., 6*0., -1., 2*0., 1., -1., 1.,0., 1.,4*0.,
     +         8*0., -1., 7*0., -1., 0., 1., 1., 1., -1.,2*0.,
     +         11*0., -1., 0., -1., 4*0., 1., 2*0., -1., 1., 1./
      DATA CODI/ 0., 0., -1., -1., 0., 0., 0., -1., 0., 0., 0., 1.,
     +           1., 0., 0. ,  0., 1., 0./
      DATA IFA/ 1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6, 3,7,8,4/
C
      NMMAST  = 70
      NSTOC   = -1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NTYTA   = 2
      NINDI   = 1
      LVOL    = 6
      RETURN
    2 CONTINUE
C
C  CALCUL DU DETERMINANT AUX 8 POINTS D INTEGRATION NUMERIQUE
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =4
      IND4 =1
      IND5 =5
      IND6 =1
      CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(1))
C
      IND3 =3
      IND4 =2
      IND5 =6
      IND6 =2
      CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(2))
C
      IND1 =3
      IND2 =4
      IND5 =7
      IND6 =3
      CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(3))
C
      IND3 =4
      IND4 =1
      IND5 =8
      IND6 =4
      CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(4))
C
      IND1 =6
      IND2 =5
      IND3 =8
      IND4 =5
      IND5 =5
      IND6 =1
      CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(5))
C
      IND3 =7
      IND4 =6
      IND5 =6
      IND6 =2
      CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(6))
C
      IND1 =7
      IND2 =8
      IND5 =7
      IND6 =3
      CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(7))
C
      IND3 =8
      IND4 =5
      IND5 =8
      IND6 =4
      CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(8))
C
      INDICV =1
    4 CONTINUE
C
C  CALCUL DE L INVERSE DE DF AUX 8 POINTS
C
      IF (INDICP) 5,5,8
    5 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =4
      IND4 =1
      IND5 =5
      IND6 =1
      CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,1))
C
      IND3 =3
      IND4 =2
      IND5 =6
      IND6 =2
      CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,2))
C
      IND1 =3
      IND2 =4
      IND5 =7
      IND6 =3
      CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,3))
C
      IND3 =4
      IND4 =1
      IND5 =8
      IND6 =4
      CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,4))
C
      IND1 =6
      IND2 =5
      IND3 =8
      IND4 =5
      IND5 =5
      IND6 =1
      CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,5))
C
      IND3 =7
      IND4 =6
      IND5 =6
      IND6 =2
      CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,6))
C
      IND1 =7
      IND2 =8
      IND5 =7
      IND6 =3
      CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,7))
C
      IND3 =8
      IND4 =5
      IND5 =8
      IND6 =4
      CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,8))
C
C  CALCUL DE DFINV*DP
C
      DO 7 K=1,8
      DO 7 I=1,3
      DO 7 J=1,8
        S=0.
        DO 6 L=1,3
        S=S+DFINV(I,L,K)*DP(L,J,K)
    6   CONTINUE
      DFIDP(I,J,K)=S
    7 CONTINUE
      INDICP = 1
    8 CONTINUE
C
C  CALCUL DE LA MATRICE DE CONDUCTIVITE
C
      IF (NOTEL(1)) 9,9,10
C
C  CAS ANISOTROPE
C
    9 CONTINUE
      TH(1,1) =VOL(1)
      TH(1,2) =VOL(2)
      TH(1,3) =VOL(4)
      TH(2,2) =VOL(3)
      TH(2,3) =VOL(5)
      TH(3,3) =VOL(6)
      TH(2,1) =TH(1,2)
      TH(3,1) =TH(1,3)
      TH(3,2) =TH(2,3)
      GO TO 12
C
C  CAS ISOTROPE
C
   10 CONTINUE
      DO 11 I=1,3
      DO 11 J=1,3
      TH(I,J) =0.0
   11 CONTINUE
      TH(1,1) =VOL(1)
      TH(2,2) =TH(1,1)
      TH(3,3) =TH(1,1)
   12 CONTINUE
C
C  CALCUL DE TH * DFIDP
C
      DO 14 K=1,8
      DO 14 I=1,3
      DO 14 J=1,8
       S=0.0
       DO 13 L=1,3
       S=S+TH(I,L)*DFIDP(L,J,K)
   13  CONTINUE
      THDFIN(I,J,K)=S
   14 CONTINUE
C
C  DESCRIPTION DES TABLEAUX IFL2  ET FL3 DANS LE TABLEAU IFL1
C
      IASIT2   = 10
      IFL1(1)  = 1
      IFL1(2)  = IASIT2
      IFL1(4)  = 1
      IFL1(6)  = 2
      IFL1(7)  = 2
      IFL1(8)  = 1
      IFL1(9)  = 8
      NREF = 0
      DO 15 J=1,6
      IF (NOREF(J).NE.0) NREF = NREF + 1
   15 CONTINUE
      IASIT3  = IASIT2 + 2*NREF
      IFL1(3) = IASIT3
      IFL1(5) = NREF
      IFL1(10)= NREF
      IAFL2   = IASIT2 + 1
      IAFL3   = IASIT3 + 1
C
C  CONTRIBUTION DES FACES
C
      NFACE =4
      IF (NOREF(1)) 20,20,16
   16 CONTINUE
      IND1 =1
      IND2 =4
      IND3 =3
      IND4 =2
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(1))
      IFL2(IAFL2)   = 1
      IFL2(IAFL2+1) = NOREF(1)
      DO 17 J=1,8
      FL3(IAFL3+J-1)  = 0.0
   17 CONTINUE
      DO 19 L=1,NFACE
      LL  = IFA(L)
      DO 19 J=1,8
      DO 18 K=1,3
      FL3(IAFL3+J-1) = FL3(IAFL3+J-1) - CODI(K,1)*THDFIN(K,J,LL)
     +                                 *DESUR(L)/(DELTA(LL)*4.)
   18 CONTINUE
   19 CONTINUE
      IAFL2   = IAFL2 + 2
      IAFL3   = IAFL3 + 8
C
   20 IF (NOREF(2)) 25,25,21
   21 CONTINUE
      IND1 =1
      IND2 =5
      IND3 =8
      IND4 =4
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(5))
      IFL2(IAFL2)   = 2
      IFL2(IAFL2+1) = NOREF(2)
      DO 22 J=1,8
      FL3(IAFL3+J-1) = 0.0
   22 CONTINUE
      DO 24 L=1,NFACE
      LL   = IFA(L+4)
      DO 24 J=1,8
      DO 23 K=1,3
      FL3(IAFL3+J-1) = FL3(IAFL3+J-1) - CODI(K,2)*THDFIN(K,J,LL)
     +                                *DESUR(L+4)/(DELTA(LL)*4.)
   23 CONTINUE
   24 CONTINUE
      IAFL2   = IAFL2 + 2
      IAFL3   = IAFL3 + 8
C
   25 IF (NOREF(3)) 30,30,26
   26 CONTINUE
      IND1 =1
      IND2 =2
      IND3 =6
      IND4 =5
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(9))
      IFL2(IAFL2)   = 3
      IFL2(IAFL2+1) = NOREF(3)
      DO 27 J=1,8
      FL3(IAFL3+J-1) = 0.0
   27 CONTINUE
      DO 29 L=1,NFACE
      LL   = IFA(L+8)
      DO 29 J=1,8
      DO 28 K=1,3
      FL3(IAFL3+J-1) = FL3(IAFL3+J-1) - CODI(K,3)*THDFIN(K,J,LL)
     +                                  *DESUR(L+8)/(DELTA(LL) *4.)
   28 CONTINUE
   29 CONTINUE
      IAFL2   = IAFL2 + 2
      IAFL3   = IAFL3 + 8
C
   30 IF (NOREF(4)) 35,35,31
   31 CONTINUE
      IND1 =5
      IND2 =6
      IND3 =7
      IND4 =8
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(13))
      IFL2(IAFL2)   = 4
      IFL2(IAFL2+1) = NOREF(4)
      DO 32 J=1,8
      FL3(IAFL3+J-1) = 0.0
   32 CONTINUE
      DO 34 L=1,NFACE
      LL   = IFA(L+12)
      DO 34 J=1,8
      DO 33 K=1,3
      FL3(IAFL3+J-1) = FL3(IAFL3+J-1) - CODI(K,4)*THDFIN(K,J,LL)
     +                                  *DESUR(L+12)/(DELTA(LL) *4.)
   33 CONTINUE
   34 CONTINUE
      IAFL2   = IAFL2 + 2
      IAFL3   = IAFL3 + 8
C
   35 IF (NOREF(5)) 40,40,36
   36 CONTINUE
      IND1 =2
      IND2 =3
      IND3 =7
      IND4 =6
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(17))
      IFL2(IAFL2)   = 5
      IFL2(IAFL2+1) = NOREF(5)
      DO 37 J=1,8
      FL3(IAFL3+J-1) = 0.0
   37 CONTINUE
      DO 39 L=1,NFACE
      LL   = IFA(L+16)
      DO 39 J=1,8
      DO 38 K=1,3
      FL3(IAFL3+J-1) = FL3(IAFL3+J-1) - CODI(K,5)*THDFIN(K,J,LL)
     +                                  *DESUR(L+16)/(DELTA(LL) *4.)
   38 CONTINUE
   39 CONTINUE
      IAFL2   = IAFL2 + 2
      IAFL3   = IAFL3 + 8
C
   40 IF (NOREF(6)) 45,45,41
   41 CONTINUE
      IND1 =3
      IND2 =7
      IND3 =8
      IND4 =4
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(21))
      IFL2(IAFL2)   = 6
      IFL2(IAFL2+1) = NOREF(6)
      DO 42 J=1,8
      FL3(IAFL3+J-1) = 0.0
   42 CONTINUE
      DO 44 L=1,NFACE
      LL   = IFA(L+20)
      DO 44 J=1,8
      DO 43 K=1,3
      FL3(IAFL3+J-1) = FL3(IAFL3+J-1) - CODI(K,6)*THDFIN(K,J,LL)
     +                                  *DESUR(L+20)/(DELTA(LL) *4.)
   43 CONTINUE
   44 CONTINUE
C
   45 CONTINUE
C
      END
