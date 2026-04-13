      SUBROUTINE TS3P1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,SUR,LSUR,NOREF,NDSM,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIRE THERMIQUE
C  ---     TETRAEDRE P1 DROIT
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
      COMMON/THELA0/INDICV,INDICS,IN3,IN4,DELTA,DESUR(12),NXZ(1007)
C
      NMMAST  = 4*NDSM
      NSTOC   =-1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 2
         LVOL    = 4*NDSM
         LSUR    = 3*NDSM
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
C     -- CONTRIBUTION VOLUMIQUE
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         DO 1 L=1,4
            XG = X(L)
            YG = Y(L)
            ZG = Z(L)
            LONG   = NDSM
            CALL SPUTTH('SOUR',NDSDE,XG,YG,ZG,LONG,VOL(1,L))
    1    CONTINUE
      END IF
      DO 2 N=1,NDSM
         DO 2 J=1,4
            BE(N,J) = VOL(N,J)*DELTA/24.
    2 CONTINUE
C
C     -- CONTRIBUTION DES FACES
C
      NFACE = 3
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
         IND1 =1
         IND2 =3
         IND3 =2
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(1))
         DO 7 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(1)*SUR(N,1)/6.
            BE(N,3) =BE(N,3)+DESUR(2)*SUR(N,2)/6.
           BE(N,2) =BE(N,2)+DESUR(3)*SUR(N,3)/6.
    7    CONTINUE
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTEL(3)) .GE. 20 ) THEN
            DO 20 L=1,3
               LL = L
               IF ( L .EQ. 2 ) LL = 4
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(2),XG,YG,ZG,LONG,SUR(1,L+3))
   20       CONTINUE
         END IF
         IND1 =1
         IND2 =4
         IND3 =3
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(4))
         DO 17 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(4)*SUR(N,4)/6.
            BE(N,4) =BE(N,4)+DESUR(5)*SUR(N,5)/6.
            BE(N,3) =BE(N,3)+DESUR(6)*SUR(N,6)/6.
   17    CONTINUE
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTEL(4)) .GE. 20 ) THEN
            DO 30 L=1,3
               LL = L
               IF ( L .EQ. 3 ) LL = 4
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(3),XG,YG,ZG,LONG,SUR(1,L+6))
   30       CONTINUE
         END IF
         IND1 =1
         IND2 =2
         IND3 =4
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(7))
         DO 13 N=1,NDSM
            BE(N,1) =BE(N,1)+DESUR(7)*SUR(N,7)/6.
            BE(N,2) =BE(N,2)+DESUR(8)*SUR(N,8)/6.
            BE(N,4) =BE(N,4)+DESUR(9)*SUR(N,9)/6.
   13    CONTINUE
      END IF
C
      IF ( NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTEL(5)) .GE. 20 ) THEN
            DO 40 L=1,3
               LL = L + 1
               XG = X(LL)
               YG = Y(LL)
               ZG = Z(LL)
               LONG   = NDSM
               CALL SPUTTH('FLUX',NOREF(4),XG,YG,ZG,LONG,SUR(1,L+9))
   40       CONTINUE
         END IF
         IND1 =2
         IND2 =3
         IND3 =4
         CALL T13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(10))
         DO 16 N=1,NDSM
            BE(N,2) =BE(N,2)+DESUR(10)*SUR(N,10)/6.
            BE(N,3) =BE(N,3)+DESUR(11)*SUR(N,11)/6.
            BE(N,4) =BE(N,4)+DESUR(12)*SUR(N,12)/6.
   16    CONTINUE
      END IF
      END
