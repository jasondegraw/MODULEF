      SUBROUTINE TS3Q1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,SUR,LSUR,NOREF,NDSM,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIRE THERMIQUE
C  ---     HEXAEDRE Q1 DROIT
C  PARAMETRES D'ENTREE  :  VOIR TS2P1D
C  -------------------
C  PARAMETRE DE SORTIE  :
C  --------------------
C  BE      : TABLEAU DES SECONDS MEMBRES
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C ...................................................................
      DIMENSION BE(NDSM,*),X(*),Y(*),Z(*),SUR(NDSM,*),VOL(NDSM,*)
      INTEGER NOREF(*),NOTEL(*)
      COMMON/THELA0/INDICV,INDICS,IN3,IN4,DELTA(8),DESUR(24),NXZ(988)
C
      NMMAST  = 8*NDSM
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 2
         LVOL    = 8*NDSM
         LSUR    = 4*NDSM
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
C
C     --  CONTRIBUTION VOLUMIQUE
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         DO 1 L=1,8
            XG = X(L)
            YG = Y(L)
            ZG = Z(L)
            LONG   = NDSM
            CALL SPUTTH('SOUR',NDSDE,XG,YG,ZG,LONG,VOL(1,L))
    1    CONTINUE
      END IF
      DO 2 N=1,NDSM
         DO 2 J=1,8
            BE(N,J) = VOL(N,J)*DELTA(J)/8.
    2 CONTINUE
C
C     --  CONTRIBUTION DES FACES
C
      NFACE =4
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTEL(2)) .GE. 20 ) THEN
            DO 10 L=1,4
               LL = L
               IF ( L .EQ. 2 ) LL = 4
               IF ( L .EQ. 4 ) LL = 2
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(1),XG,YG,ZG,LONG,SUR(1,L))
   10       CONTINUE
         END IF
         IND1 =1
         IND2 =4
         IND3 =3
         IND4 =2
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(1))
         DO 11 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(1)*SUR(N,1)/4.
            BE(N,4) =BE(N,4)+DESUR(2)*SUR(N,2)/4.
            BE(N,3) =BE(N,3)+DESUR(3)*SUR(N,3)/4.
            BE(N,2) =BE(N,2)+DESUR(4)*SUR(N,4)/4.
   11    CONTINUE
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTEL(3)) .GE. 20 ) THEN
            DO 20 L=1,4
               LL = L
               IF ( L .EQ. 2 ) LL = 5
               IF ( L .EQ. 3 ) LL = 8
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(2),XG,YG,ZG,LONG,SUR(1,L+4))
   20       CONTINUE
         END IF
         IND1 =1
         IND2 =5
         IND3 =8
         IND4 =4
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(5))
         DO 21 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(5)*SUR(N,5)/4.
            BE(N,5) =BE(N,5)+DESUR(6)*SUR(N,6)/4.
            BE(N,8) =BE(N,8)+DESUR(7)*SUR(N,7)/4.
            BE(N,4) =BE(N,4)+DESUR(8)*SUR(N,8)/4.
   21    CONTINUE
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTEL(4)) .GE. 20 ) THEN
            DO 30 L=1,4
               LL = L
               IF ( L .EQ. 3 ) LL = 6
               IF ( L .EQ. 4 ) LL = 5
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(3),XG,YG,ZG,LONG,SUR(1,L+8))
   30       CONTINUE
         END IF
         IND1 =1
         IND2 =2
         IND3 =6
         IND4 =5
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(9))
         DO 31 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(9)*SUR(N,9)/4.
            BE(N,2) =BE(N,2)+DESUR(10)*SUR(N,10)/4.
            BE(N,6) =BE(N,6)+DESUR(11)*SUR(N,11)/4.
            BE(N,5) =BE(N,5)+DESUR(12)*SUR(N,12)/4.
   31    CONTINUE
      END IF
C
      IF ( NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTEL(5)) .GE. 20 ) THEN
            DO 40 L=1,4
               LL = L + 4
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(4),XG,YG,ZG,LONG,SUR(1,L+12))
   40       CONTINUE
         END IF
         IND1 =5
         IND2 =6
         IND3 =7
         IND4 =8
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(13))
         DO 41 N=1,NDSM
            BE(N,5) =BE(N,5)+DESUR(13)*SUR(N,13)/4.
            BE(N,6) =BE(N,6)+DESUR(14)*SUR(N,14)/4.
            BE(N,7) =BE(N,7)+DESUR(15)*SUR(N,15)/4.
            BE(N,8) =BE(N,8)+DESUR(16)*SUR(N,16)/4.
   41   CONTINUE
      END IF
C
      IF ( NOREF(5) .GT. 0 ) THEN
         IF ( ABS(NOTEL(6)) .GE. 20 ) THEN
            DO 50 L=1,4
               LL = L + 1
               IF ( L .EQ. 3 ) LL = 7
               IF ( L .EQ. 4 ) LL = 6
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(5),XG,YG,ZG,LONG,SUR(1,L+16))
   50       CONTINUE
         END IF
         IND1 =2
         IND2 =3
         IND3 =7
         IND4 =6
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(17))
         DO 51 N=1,NDSM
            BE(N,2) =BE(N,2)+DESUR(17)*SUR(N,17)/4.
            BE(N,3) =BE(N,3)+DESUR(18)*SUR(N,18)/4.
            BE(N,7) =BE(N,7)+DESUR(19)*SUR(N,19)/4.
            BE(N,6) =BE(N,6)+DESUR(20)*SUR(N,20)/4.
   51    CONTINUE
      END IF
C
      IF ( NOREF(6) .GT. 0 ) THEN
         IF ( ABS(NOTEL(7)) .GE. 20 ) THEN
            DO 60 L=1,4
               LL = L + 2
               IF ( L .EQ. 3 ) LL = 8
               IF ( L .EQ. 4 ) LL = 7
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(6),XG,YG,ZG,LONG,SUR(1,L+20))
   60       CONTINUE
         END IF
         IND1 =3
         IND2 =4
         IND3 =8
         IND4 =7
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(21))
         DO 61 N=1,NDSM
            BE(N,3) =BE(N,3)+DESUR(21)*SUR(N,21)/4.
            BE(N,4) =BE(N,4)+DESUR(22)*SUR(N,22)/4.
            BE(N,8) =BE(N,8)+DESUR(23)*SUR(N,23)/4.
            BE(N,7) =BE(N,7)+DESUR(24)*SUR(N,24)/4.
   61    CONTINUE
      END IF
      END
