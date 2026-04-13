      SUBROUTINE TRM3T1(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  NDSDE,NOREF,VOLUME,LVOLUM,SURFAC,LSURFA,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULE LA MATRICE ELEMENTAIRE DE RIGIDITE POUR UN PROBLEME
C  ---   THERMIQUE EN FORMULATION MIXTE , ELEMENT TETR M3T1
C  PARAMETRES D'ENTREE :  VOIR TR2P1D
C  -------------------
C  PARAMETRE RESULTAT :
C  ------------------
C  AE : MATRICE ELEMENTAIRE DE RIGIDITE
C       SEULE LA PARTIE SUPERIEURE EST STOCKEE,SOUS FORME D UN TABLEAU
C       NUMEROTE DE GAUCHE A DROITE,DE HAUT EN BAS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DUPUY J M,LAN189,PARIS,JUILLET 1980
C  ...................................................................
      DOUBLE PRECISION AE,VOLUME,XK,SURFAC,A
      INTEGER          NOTEL(*),NDSDE,NOREF(*)
      DIMENSION X(*),Y(*),Z(*),VOLUME(*),SURFAC(*),AE( *)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(6),XX(5),YY(5),
     +    ZZ(5),XD(4),YD(4),ZD(4),D1,D2,D3,D4,D,A(6),SENS(4),
     +    K1,K2,K3,XG,YG,ZG,VAL(948)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 10*NBREMO
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 1
         LVOLUM = 6*NBREMO
         LSURFA = NBREMO
         RETURN
      END IF
C
C     -- CALCUL DE LA MATRICE DE CONDUCTIVITE
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YG     = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         ZG     = ( Z(1) + Z(2) + Z(3) + Z(4) ) / 4.
         LONG   = 1
         IF ( NOTEL(1) .LT. 0 ) LONG = 6
         CALL SPUTTH('COND',NDSDE,XG,YG,ZG,LONG,VAL)
         DO 15 I=1,LONG
            VOLUME(I)=VAL(I)
 15      CONTINUE
      END IF
C
      IF ( NOTEL(1) .GT. 0 ) THEN
C         -- CAS ISOTROPE
          DO 6 I=1,3
             I1=I+1
             IF(  I1 .EQ. 4 ) GO TO 9
             DO 7 J=I1,3
                N1=(J-1)*J/2+I
                XK(N1) = 0.D0
    7        CONTINUE
    9        CONTINUE
             N1 = (I+1)*I/2
             XK(N1) = 1. / VOLUME(1)
    6    CONTINUE
      ELSE
C        --  CAS ANISOTROPE
         NVOL = 3
         LVOL = 6
         CALL CHOLOC(VOLUME,LVOL,NVOL)
         NTM  = 1
         CALL INVLOC(VOLUME,XK,LVOL,NVOL,NTM)
      END IF
C
      DO 20 I=1,4
         IF (NOREF(I) .GT. 0 ) THEN
           IF ( ABS(NOTEL(1+I)) .GE. 20 ) THEN
            GOTO( 21 , 22 , 23 , 24 ) , I
C           FACE 1
 21         K1 = 1
            K2 = 2
            K3 = 3
            GOTO 25
C           FACE 2
 22         K1 = 1
            K2 = 3
            K3 = 4
            GOTO 25
C           FACE 3
 23         K1 = 1
            K2 = 2
            K3 = 4
            GOTO 25
C           FACE 4
 24         K1 = 2
            K2 = 3
            K3 = 4
C           LES COORDONNEES DU BARYCENTRE DE LA FACE I
 25         XG = ( X(K1) + X(K2) + X(K3) ) / 3.
            YG = ( Y(K1) + Y(K2) + Y(K3) ) / 3.
            ZG = ( Z(K1) + Z(K2) + Z(K3) ) / 3.
            CALL SPUTTH('ECHA',NOREF(I),XG,YG,ZG,1,VAL)
            SURFAC(I)=VAL(1)
           END IF
         END IF
 20   CONTINUE
C
      CALL CRM3T1(X,Y,Z,SURFAC,AE)
      INDICS = 1
      END
