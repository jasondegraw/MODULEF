      SUBROUTINE TR3P1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,SUR,LSUR,NOREF,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RIGIDITE
C  ---     TETRAEDRE P1 DROIT
C  PARAMETRES D''ENTREE  :  VOIR TR2P1D
C  --------------------
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE     : MATRICE DE RIGIDITE . SYMETRIQUE
C            STOCKEE DE HAUT EN BAS ET DE GAUCHE VERS LA DROITE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C ...................................................................
      DIMENSION AE(*),X(*),Y(*),Z(*),SUR(*),VOL(*),NOREF(*),NOTELM(*)
      DIMENSION DP(3,4)
      COMMON/THELA0/INDICV,INDICS,INDICP,IN4,DELTA,DESUR(12),
     +              TH(3,3),DFINV(3,3),THDFIN(3,4),
     +              DFIDP(3,4),NXZ(965)
      DATA DP/ -1., -1., -1., 1., 3*0., 1., 3*0., 1./
C
      NMMAST  = 10
      NSTOC   = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 1
         LVOL    = 6
         LSUR    = 3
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
C     --  CALCUL DE L INVERSE DE DF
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
C  CALCUL DE LA MATRICE DE CONDUCTIVITE
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YG     = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         ZG     = ( Z(1) + Z(2) + Z(3) + Z(4) ) / 4.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 6
         CALL SPUTTH('COND',NDSDE,XG,YG,ZG,LONG,VOL(1))
      END IF
      IF ( NOTELM(1) .LT. 0 ) THEN
C       --   CAS ANISOTROPE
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
C     --  CALCUL DE T DP *T DFINV *TH *DFIDP
C         SOMMATION POUR LE CALCUL DES AE
C
      DO 16 J=1,4
         DO 16 I=1,J
            S=0.0
            DO 15 L=1,3
               S=S+DFIDP(L,I)*THDFIN(L,J)
   15       CONTINUE
            KK = J*(J-1)/2+I
            AE(KK) = S/(DELTA*6.)
   16 CONTINUE
C
C     --  CONTRIBUTION DES FACES
C
      NFACE = 3
      IF (NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
            DO 20 K=1,3
               KK = K
               IF ( K .EQ. 2 ) KK = 3
               IF ( K .EQ. 3 ) KK = 2
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(1),XG,YG,ZG,LONG,SUR(K))
   20       CONTINUE
         END IF
         IND1 =1
         IND2 =3
         IND3 =2
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(1))
         AE(1)  =AE(1)+SUR(1)*DESUR(1)/6.
         AE(6)  =AE(6)+SUR(2)*DESUR(2)/6.
         AE(3)  =AE(3)+SUR(3)*DESUR(3)/6.
      END IF
C
      IF (NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
            DO 30  K=1,3
               KK = K
               IF ( K .EQ. 2 ) KK = 4
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(2),XG,YG,ZG,LONG,SUR(K+3))
   30       CONTINUE
         END IF
         IND1 =1
         IND2 =4
         IND3 =3
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(4))
         AE(1)  =AE(1)+SUR(4)*DESUR(4)/6.
         AE(10) =AE(10)+SUR(5)*DESUR(5)/6.
         AE(6) =AE(6)+SUR(6)*DESUR(6)/6.
      END IF
C
      IF (NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
            DO 40 K=1,3
               KK = K
               IF ( K .EQ. 3 ) KK = 4
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(3),XG,YG,ZG,LONG,SUR(K+6))
   40       CONTINUE
         END IF
         IND1 =1
         IND2 =2
         IND3 =4
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(7))
         AE(1)  =AE(1)+SUR(7)*DESUR(7)/6.
         AE(3)  =AE(3)+SUR(8)*DESUR(8)/6.
         AE(10) =AE(10)+SUR(9)*DESUR(9)/6.
      END IF
C
      IF (NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTELM(5)) .GE. 20 ) THEN
            DO 50 K=1,3
               KK = K + 1
               XG = X(KK)
               YG = Y(KK)
               ZG = Z(KK)
               LONG   = 1
               CALL SPUTTH('ECHA',NOREF(4),XG,YG,ZG,LONG,SUR(K+9))
   50       CONTINUE
         END IF
         IND1 =2
         IND2 =3
         IND3 =4
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(10))
         AE(3) =AE(3)+SUR(10)*DESUR(10)/6.
         AE(6) =AE(6)+SUR(11)*DESUR(11)/6.
         AE(10) =AE(10)+SUR(12)*DESUR(12)/6.
      END IF
      END
