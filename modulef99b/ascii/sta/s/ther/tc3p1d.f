      SUBROUTINE TC3P1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,NOREF,IFL1,IFL2,FL3)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU FLUX ELEMENTAIRE
C  ---     TETRAEDRE P1 DROIT
C  PARAMETRES D'ENTREE  :  VOIR TC2P1D
C  -------------------
C  PARAMETRE DE SORTIE  :
C  --------------------
C  IFL1     : TABLEAU DESCRIPTIF DES TABLEAUX IFL2 ET FL3
C  IFL2     : TABLEAU DESCRIPTIF  DES FACES REFERENCEES DE L ELEMENT
C  FL3      : TABLEAU FLUX ELEMENTAIRE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C ...................................................................
      DIMENSION X(*),Y(*),Z(*),VOL(*)
      INTEGER NOREF(*),NOTELM(*)
      DIMENSION IFL1(*),IFL2(*),FL3(*),DP(3,4),CODI(3,4)
      COMMON/THELA0/INDICV,INDICS,INDICP,IN4,DELTA,DESUR(12),
     +              TH(3,3),DFINV(3,3),THDFIN(3,4),
     +              DFIDP(3,4),NXZ(965)
      DATA DP   / -1., -1., -1., 1., 3*0., 1., 3*0., 1./
      DATA CODI/ 0., 0., -1., -1., 0., 0., 0., -1., 0., 0., 0., 0./
C
      CODI(3,4) = SQRT(3.)/3.
      CODI(2,4) = CODI(3,4)
      CODI(1,4) = CODI(3,4)
      NMMAST  = 34
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 1
         LVOL    = 6
         RETURN
      END IF
C
      IF ( INDICV .LE. 0 ) THEN
         IND1 =2
         IND2 =1
         IND3 =3
         IND4 =1
         IND5 =4
         IND6 =1
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
C
         INDICV =1
      END IF
C
C     --  CALCUL DE L INVERSE DE DF
C
      IF ( INDICP .LE. 0 ) THEN
         IND1 =2
         IND2 =1
         IND3 =3
         IND4 =1
         IND5 =4
         IND6 =1
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1))
C        --  CALCUL DE DFINV*DP
         DO 7 I=1,3
            DO 7 J=1,4
               S=0.
               DO 6 L=1,3
                  S=S+DFINV(I,L)*DP(L,J)
    6          CONTINUE
               DFIDP(I,J)=S
    7    CONTINUE
         INDICP = 1
      END IF
C
C     -- CALCUL DE LA MATRICE DE CONDUCTIVITE
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YG     = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         ZG     = ( Z(1) + Z(2) + Z(3) + Z(4) ) / 4.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 6
         CALL SPUTTH('COND',NDSDE,XG,YG,ZG,LONG,VOL(1))
      END IF
C
      IF ( NOTELM(1) .LE. 0 ) THEN
C        --  CAS ANISOTROPE
         TH(1,1) =VOL(1)
         TH(1,2) =VOL(2)
         TH(1,3) =VOL(4)
         TH(2,2) =VOL(3)
         TH(2,3) =VOL(5)
         TH(3,3) =VOL(6)
         TH(2,1) =TH(1,2)
         TH(3,1) =TH(1,3)
         TH(3,2) =TH(2,3)
      ELSE
C        --  CAS ISOTROPE
         DO 11 I=1,3
            DO 11 J=1,3
              TH(I,J) =0.0
   11    CONTINUE
         TH(1,1) =VOL(1)
         TH(2,2) =TH(1,1)
         TH(3,3) =TH(1,1)
      END IF
C
C     --  CALCUL DE TH * DFIDP
C
      DO 14 I=1,3
         DO 14 J=1,4
            S=0.0
            DO 13 L=1,3
               S=S+TH(I,L)*DFIDP(L,J)
   13       CONTINUE
            THDFIN(I,J)=S
   14 CONTINUE
C
C  DESCRIPTION DES TABLEAUX IFL2 ET FL3 DANS LE TABLEAU IFL1
C
      IASIT2   = 10
      NBFAC    = 4
      IASIT3   = IASIT2 + 2 * NBFAC
      IFL1(1)  =  1
      IFL1(2)  = IASIT2
      IFL1(3)  = IASIT3
      IFL1(4)  = 1
      IFL1(5)  = 2
      IFL1(6)  = NBFAC
      IFL1(7)  = 2
      IFL1(8)  = 1
      IFL1(9)  = 4
      IFL1(10) = 0
C
      IAFL2    = IASIT2 + 1
      IAFL3    = IASIT3 + 1
C
C     --  CONTRIBUTION DES FACES
C
      NFACE = 3
C     -- FACE 1 :
      IND1 =1
      IND2 =3
      IND3 =2
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(1))
      IFL2(IAFL2)   = 1
      IFL2(IAFL2+1) = NOREF(1)
      DO 17 J=1,4
         FL3(IAFL3+J-1) = 0.0
   17 CONTINUE
      DO 19 L=1,3
         DO 19 J=1,4
            DO 18 K=1,3
               FL3(IAFL3+J-1) = FL3(IAFL3+J-1)-CODI(K,1)*THDFIN(K,J)
     +                         *DESUR(L)/(DELTA*6.)
   18       CONTINUE
   19 CONTINUE
      IAFL2  = IAFL2 + 2
      IAFL3  = IAFL3 + 4
C     -- FACE 2 :
      IND1 =1
      IND2 =4
      IND3 =3
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(4))
      IFL2(IAFL2)   = 2
      IFL2(IAFL2+1) = NOREF(2)
      DO 22 J=1,4
         FL3(IAFL3+J-1) = 0.0
   22 CONTINUE
      DO 24 L=1,3
         DO 24 J=1,4
            DO 23 K=1,3
               FL3(IAFL3+J-1) = FL3(IAFL3+J-1)-CODI(K,2)*THDFIN(K,J)
     +                         *DESUR(L+3)/(DELTA*6.)
   23       CONTINUE
   24 CONTINUE
      IAFL2  = IAFL2 + 2
      IAFL3  = IAFL3 + 4
C     -- FACE 3 :
      IND1 =1
      IND2 =2
      IND3 =4
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(7))
      IFL2(IAFL2)   = 3
      IFL2(IAFL2+1) = NOREF(3)
      DO 27 J=1,4
         FL3(IAFL3+J-1) = 0.0
   27 CONTINUE
      DO 29 L=1,3
         DO 29 J=1,4
            DO 28 K=1,3
               FL3(IAFL3+J-1) = FL3(IAFL3+J-1)-CODI(K,3)*THDFIN(K,J)
     +                         *DESUR(L+6)/(DELTA*6.)
   28       CONTINUE
   29 CONTINUE
      IAFL2  = IAFL2 + 2
      IAFL3  = IAFL3 + 4
C     -- FACE 4 :
      IND1 =2
      IND2 =3
      IND3 =4
      CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(10))
      IFL2(IAFL2)   = 4
      IFL2(IAFL2+1) = NOREF(4)
      DO 32 J=1,4
         FL3(IAFL3+J-1) = 0.0
   32 CONTINUE
      DO 34 L=1,3
         DO 34 J=1,4
            DO 33 K=1,3
               FL3(IAFL3+J-1) = FL3(IAFL3+J-1)-CODI(K,4)*THDFIN(K,J)
     +                         *DESUR(L+9)/(DELTA*6.)
   33       CONTINUE
   34 CONTINUE
      END
