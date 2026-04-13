      SUBROUTINE TR3Q1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,SUR,LSUR,NOREF,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RIGIDITE
C  ---     HEXAEDRE Q1 DROIT
C  PARAMETRES D'ENTREE  :  VOIR TR2P1D
C  -------------------
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE     : MATRICE DE RIGIDITE . SYMETRIQUE
C            STOCKEE DE HAUT EN BAS ET DE GAUCHE VERS LA DROITE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C ...................................................................
      DIMENSION AE(*),X(*),Y(*),Z(*),SUR(*),VOL(*),NOREF(*),NOTELM(*)
      DIMENSION DP(3,8,8)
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
C
      NMMAST  = 36
      NSTOC   = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 1
         LVOL    = 6
         LSUR    = 4
         RETURN
      END IF
C
      IF ( INDICV .LE. 0 ) THEN
         IND1 =2
         IND2 =1
         IND3 =4
         IND4 =1
         IND5 =5
         IND6 =1
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(1))
         IND3 =3
         IND4 =2
         IND5 =6
         IND6 =2
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(2))
         IND1 =3
         IND2 =4
         IND5 =7
         IND6 =3
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(3))
         IND3 =4
         IND4 =1
         IND5 =8
         IND6 =4
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(4))
         IND1 =6
         IND2 =5
         IND3 =8
         IND4 =5
         IND5 =5
         IND6 =1
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(5))
         IND3 =7
         IND4 =6
         IND5 =6
         IND6 =2
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(6))
         IND1 =7
         IND2 =8
         IND5 =7
         IND6 =3
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(7))
         IND3 =8
         IND4 =5
         IND5 =8
         IND6 =4
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(8))
C
         INDICV =1
      END IF
C     --  CALCUL DE L INVERSE DE DF AUX 8 POINTS
      IF ( INDICP .LE. 0 ) THEN
         IND1 =2
         IND2 =1
         IND3 =4
         IND4 =1
         IND5 =5
         IND6 =1
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,1))
         IND3 =3
         IND4 =2
         IND5 =6
         IND6 =2
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,2))
         IND1 =3
         IND2 =4
         IND5 =7
         IND6 =3
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,3))
         IND3 =4
         IND4 =1
         IND5 =8
         IND6 =4
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,4))
         IND1 =6
         IND2 =5
         IND3 =8
         IND4 =5
         IND5 =5
         IND6 =1
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,5))
         IND3 =7
         IND4 =6
         IND5 =6
         IND6 =2
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,6))
         IND1 =7
         IND2 =8
         IND5 =7
         IND6 =3
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,7))
         IND3 =8
         IND4 =5
         IND5 =8
         IND6 =4
         CALL T33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,8))
C        --   CALCUL DE DFINV*DP
         DO 7 K=1,8
            DO 7 I=1,3
               DO 7 J=1,8
                  S=0.
                  DO 6 L=1,3
                     S=S+DFINV(I,L,K)*DP(L,J,K)
    6             CONTINUE
                  DFIDP(I,J,K)=S
    7    CONTINUE
         INDICP = 1
      END IF
C
C  CALCUL DE LA MATRICE DE CONDUCTIVITE
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8) ) / 8.
         YG = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8) ) / 8.
         ZG = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8) ) / 8.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 6
         CALL SPUTTH('COND',NDSDE,XG,YG,ZG,LONG,VOL(1))
      END IF
      IF ( NOTELM(1) .LT. 0 ) THEN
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
      DO 14 K=1,8
         DO 14 I=1,3
            DO 14 J=1,8
               S=0.0
               DO 13 L=1,3
                  S=S+TH(I,L)*DFIDP(L,J,K)
   13          CONTINUE
               THDFIN(I,J,K)=S
   14 CONTINUE
C
C     --  CALCUL DE T DP *T DFINV *TH *DFIDP
C         CALCUL DE AE PAR SOMMATION
C
      DO 15 J=1,36
         AE(J) = 0.0
   15 CONTINUE
      DO 17 K=1,8
         DO 17 J=1,8
            DO 17 I=1,J
               S=0.0
               DO 16 L=1,3
                  S=S+DFIDP(L,I,K)*THDFIN(L,J,K)
   16          CONTINUE
               KK = J*(J-1)/2+I
               AE(KK) = AE(KK) +S/(DELTA(K)*8.)
   17 CONTINUE
C
C     --  CONTRIBUTION DES FACES
C
      NFACE = 4
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
            DO 20 K=1,4
               KK = K
               IF ( K .EQ. 2 ) KK = 4
               IF ( K .EQ. 4 ) KK = 2
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(1),XG,YG,ZG,LONG,SUR(K))
   20       CONTINUE
         END IF
         IND1 =1
         IND2 =4
         IND3 =3
         IND4 =2
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(1))
         AE(1)  =AE(1)+SUR(1)*DESUR(1)/4.
         AE(10) =AE(10)+SUR(2)*DESUR(2)/4.
         AE(6)  =AE(6)+SUR(3)*DESUR(3)/4.
         AE(3)  =AE(3)+SUR(4)*DESUR(4)/4.
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
            DO 30 K=1,4
               KK = K
               IF ( K .EQ. 2 ) KK = 5
               IF ( K .EQ. 3 ) KK = 8
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(2),XG,YG,ZG,LONG,SUR(K+4))
   30       CONTINUE
         END IF
         IND1 =1
         IND2 =5
         IND3 =8
         IND4 =4
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(5))
         AE(1)  =AE(1)+SUR(5)*DESUR(5)/4.
         AE(15) =AE(15)+SUR(6)*DESUR(6)/4.
         AE(36) =AE(36)+SUR(7)*DESUR(7)/4.
         AE(10) =AE(10)+SUR(8)*DESUR(8)/4.
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
            DO 40 K=1,4
               KK = K
               IF ( K .EQ. 3 ) KK = 6
               IF ( K .EQ. 4 ) KK = 5
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(3),XG,YG,ZG,LONG,SUR(K+8))
   40       CONTINUE
         END IF
         IND1 =1
         IND2 =2
         IND3 =6
         IND4 =5
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(9))
         AE(1)  =AE(1)+SUR(9)*DESUR(9)/4.
         AE(3)  =AE(3)+SUR(10)*DESUR(10)/4.
         AE(21) =AE(21)+SUR(11)*DESUR(11)/4.
         AE(15) =AE(15)+SUR(12)*DESUR(12)/4.
      END IF
C
      IF ( NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTELM(5)) .GE. 20 ) THEN
            DO 50 K=1,4
               KK = K + 4
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(4),XG,YG,ZG,LONG,SUR(K+12))
   50       CONTINUE
         END IF
         IND1 =5
         IND2 =6
         IND3 =7
         IND4 =8
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(13))
         AE(15) =AE(15)+SUR(13)*DESUR(13)/4.
         AE(21) =AE(21)+SUR(14)*DESUR(14)/4.
         AE(28) =AE(28)+SUR(15)*DESUR(15)/4.
         AE(36) =AE(36)+SUR(16)*DESUR(16)/4.
      END IF
C
      IF ( NOREF(5) .GT. 0 ) THEN
         IF ( ABS(NOTELM(6)) .GE. 20 ) THEN
            DO 60 K=1,4
               KK = K + 1
               IF ( K .EQ. 3 ) KK = 7
               IF ( K .EQ. 4 ) KK = 6
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(5),XG,YG,ZG,LONG,SUR(K+16))
   60       CONTINUE
         END IF
         IND1 =2
         IND2 =3
         IND3 =7
         IND4 =6
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(17))
         AE(3)  =AE(3)+SUR(17)*DESUR(17)/4.
         AE(6)  =AE(6)+SUR(18)*DESUR(18)/4.
         AE(28) =AE(28)+SUR(19)*DESUR(19)/4.
         AE(21) =AE(21)+SUR(20)*DESUR(20)/4.
      END IF
C
      IF ( NOREF(6) .GT. 0 ) THEN
         IF ( ABS(NOTELM(7)) .GE. 20 ) THEN
            DO 70 K=1,4
               KK = K + 2
               IF ( K .EQ. 3 ) KK = 8
               IF ( K .EQ. 4 ) KK = 7
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(6),XG,YG,ZG,LONG,SUR(K+20))
   70       CONTINUE
        END IF
         IND1 =3
         IND2 =4
         IND3 =8
         IND4 =7
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(21))
         AE(6)  =AE(6)+SUR(21)*DESUR(21)/4.
         AE(10) =AE(10)+SUR(22)*DESUR(22)/4.
         AE(36) =AE(36)+SUR(23)*DESUR(23)/4.
         AE(28) =AE(28)+SUR(24)*DESUR(24)/4.
      END IF
      END
