      SUBROUTINE TS3R1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,SUR,LSUR,NOREF,NDSM,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIRE THERMIQUE
C  ---     PENTAEDRE R1 DROIT
C  PARAMETRES D'ENTREE  :  VOIR TS2P1D
C  -------------------
C  PARAMETRE DE SORTIE  :
C  --------------------
C  BE      : TABLEAU DES SECONDS MEMBRES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C ...................................................................
      DIMENSION BE(NDSM,*),X(*),Y(*),Z(*),SUR(NDSM,*),VOL(NDSM,*)
      INTEGER NOREF(*),NOTEL(*)
      COMMON/THELA0/INDICV,INDICS,IN3,IN4,DELTA(6),DESUR(18),NXZ(996)
C
      NMMAST  = 6*NDSM
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 2
         LVOL    = 6*NDSM
         LSUR    = 4*NDSM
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
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(1))
         IND5 =5
         IND6 =2
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(2))
         IND5 =6
         IND6 =3
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(3))
         IND1 =5
         IND2 =4
         IND3 =6
         IND4 =4
         IND5 =4
         IND6 =1
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(4))
         IND5 =5
         IND6 =2
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(5))
         IND5 =6
         IND6 =3
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(6))
C
         INDICV =1
      END IF
C
C     --  CONTRIBUTION VOLUMIQUE
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         DO 1 L=1,6
            XG = X(L)
            YG = Y(L)
            ZG = Z(L)
            LONG   = NDSM
            CALL SPUTTH('SOUR',NDSDE,XG,YG,ZG,LONG,VOL(1,L))
    1    CONTINUE
      END IF
      DO 5 N=1,NDSM
         DO 5 J=1,6
            BE(N,J) = VOL(N,J)*DELTA(J)/12.
    5 CONTINUE
C
C     --  CONTRIBUTION DES FACES
C
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTEL(2)) .GE. 20 ) THEN
            DO 10 L=1,3
               LL = L
               IF ( L .EQ. 2 ) LL = 3
               IF ( L .EQ. 3 ) LL = 2
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(1),XG,YG,ZG,LONG,SUR(1,L))
   10       CONTINUE
         END IF
         NFACE = 3
         IND1 =1
         IND2 =3
         IND3 =2
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(1))
         DO 11 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(1)*SUR(N,1)/6.
            BE(N,3) =BE(N,3)+DESUR(2)*SUR(N,2)/6.
            BE(N,2) =BE(N,2)+DESUR(3)*SUR(N,3)/6.
   11    CONTINUE
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTEL(3)) .GE. 20 ) THEN
            DO 20 L=1,4
               LL = L
               IF ( L .EQ. 2 ) LL = 4
               IF ( L .EQ. 3 ) LL = 6
               IF ( L .EQ. 4 ) LL = 3
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(2),XG,YG,ZG,LONG,SUR(1,L+4))
   20       CONTINUE
         END IF
         NFACE = 4
         IND1 =1
         IND2 =4
         IND3 =6
         IND4 =3
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(4))
         DO 21 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(4)*SUR(N,5)/4.
            BE(N,4) =BE(N,4)+DESUR(5)*SUR(N,6)/4.
            BE(N,6) =BE(N,6)+DESUR(6)*SUR(N,7)/4.
            BE(N,3) =BE(N,3)+DESUR(7)*SUR(N,8)/4.
   21   CONTINUE
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTEL(4)) .GE. 20 ) THEN
            DO 30 L=1,4
               LL = L
               IF ( L .EQ. 3 ) LL = 5
               IF ( L .EQ. 4 ) LL = 4
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(3),XG,YG,ZG,LONG,SUR(1,L+8))
   30       CONTINUE
         END IF
         NFACE = 4
         IND1 =1
         IND2 =2
         IND3 =5
         IND4 =4
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(8))
         DO 31 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(8)*SUR(N,9)/4.
            BE(N,2) =BE(N,2)+DESUR(9)*SUR(N,10)/4.
            BE(N,5) =BE(N,5)+DESUR(10)*SUR(N,11)/4.
            BE(N,4) =BE(N,4)+DESUR(11)*SUR(N,12)/4.
   31    CONTINUE
      END IF
C
      IF ( NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTEL(5)) .GE. 20 ) THEN
            DO 40 L=1,3
               LL = L + 3
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(4),XG,YG,ZG,LONG,SUR(1,L+12))
   40       CONTINUE
         END IF
         NFACE = 3
         IND1 =4
         IND2 =5
         IND3 =6
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(12))
         DO 41 N=1,NDSM
            BE(N,4) =BE(N,4)+DESUR(12)*SUR(N,13)/6.
            BE(N,5) =BE(N,5)+DESUR(13)*SUR(N,14)/6.
            BE(N,6) =BE(N,6)+DESUR(14)*SUR(N,15)/6.
   41    CONTINUE
      END IF
C
      IF ( NOREF(5) .GT. 0 ) THEN
         IF ( ABS(NOTEL(6)) .GE. 20 ) THEN
            DO 50 L=1,4
               LL = L + 1
               IF ( L .EQ. 3 ) LL = 6
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(5),XG,YG,ZG,LONG,SUR(1,L+16))
   50       CONTINUE
         END IF
         NFACE = 4
         IND1 =2
         IND2 =3
         IND3 =6
         IND4 =5
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(15))
         DO 51 N=1,NDSM
            BE(N,2) =BE(N,2)+DESUR(15)*SUR(N,17)/4.
            BE(N,3) =BE(N,3)+DESUR(16)*SUR(N,18)/4.
            BE(N,6) =BE(N,6)+DESUR(17)*SUR(N,19)/4.
            BE(N,5) =BE(N,5)+DESUR(18)*SUR(N,20)/4.
   51    CONTINUE
      END IF
      END
