      SUBROUTINE TRM3H1(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  NDSDE,NOREF,VOLUME,LVOLUM,SURFAC,LSURFA,LCPT,AE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCULE LA MATRICE ELEMENTAIRE DE RIGIDITE POUR UN PROBLEME
C   ---   THERMIQUE EN FORMULATION MIXTE , ELEMENT : HEXA M3H1
C   PARAMETRES D'ENTREE : VOIR TR2P1D
C   -------------------
C   PARAMETRE RESULTAT :
C   -----------------
C   AE : MATRICE ELEMENTAIRE DE RIGIDITE
C        SEULE LA PARTIE SUPERIEURE EST STOCKEE,SOUS FORME D UN TABLEAU
C        NUMEROTE DE GAUCHE A DROITE,DE HAUT EN BAS
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DUPUY J M,LAN189,PARIS,JUILLET 1980
C   ....................................................................
      DOUBLE PRECISION XK,AA,BB,DD,XD1,XD2,XD3,DET,AB
     +                 ,VOLUME,SURFAC,AE,PFB,PB4
      INTEGER          NOTEL(*),NDSDE,NOREF(*)
      DIMENSION X(*),Y(*),Z(*),VOLUME(*),SURFAC(*),AE( *)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/THELA0/INDICV,INDICS,INDICP(8),XK(6),AA(3,10),BB(3,16)
     +  ,DD(3,3),XD1,XD2,XD3,DET,AB(6),PFB(8,21),PB4(8,16),
     +   XX(12),YY(12),ZZ(12),XD(9),SENS(6),I,J,XNT(3),
     +   K1,K2,K3,K4,XG,YG,ZG,VAL(153)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 21*NBREMO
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
         XG     = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8) ) / 8.
         YG     = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8) ) / 8.
         ZG     = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8) ) / 8.
         LONG   = 1
         IF ( NOTEL(1) .LT. 0 ) LONG = 6
         CALL SPUTTH('COND',NDSDE,XG,YG,ZG,LONG,VAL)
         DO 15 I=1,LONG
            VOLUME(I)=VAL(I)
 15      CONTINUE
      END IF
C
      IF ( NOTEL(1) .GT. 0 ) THEN
C        -- CAS ISOTROPE
         DO 6 I=1,3
            I1=I+1
            IF(I1.EQ.4) GOTO 9
            DO 7 J=I1,3
               N1=(J-1)*J/2+I
               XK(N1)=0.D0
    7       CONTINUE
    9       CONTINUE
            N1=(I+1)*I/2
            XK(N1)=1./VOLUME(1)
    6    CONTINUE
      ELSE
C        -- CAS ANISOTROPE
         NVOL = 3
         LVOL = 6
         CALL CHOLOC(VOLUME,LVOL,NVOL)
         NTM  = 1
         CALL INVLOC(VOLUME,XK,LVOL,NVOL,NTM)
      END IF
C
      DO 20 I=1,6
         IF (NOREF(I) .GT. 0 ) THEN
           IF ( ABS(NOTEL(1+I)) .GE. 20 ) THEN
            GOTO( 21 , 22 , 23 , 24 , 25 , 26 ) , I
C           FACE 1
 21         K1 = 1
            K2 = 2
            K3 = 3
            K4 = 4
            GOTO 28
C           FACE 2
 22         K1 = 1
            K2 = 4
            K3 = 5
            K4 = 8
            GOTO 28
C           FACE 3
 23         K1 = 1
            K2 = 2
            K3 = 5
            K4 = 6
            GOTO 28
C           FACE 4
 24         K1 = 5
            K2 = 6
            K3 = 7
            K4 = 8
            GOTO 28
C           FACE 5
 25         K1 = 2
            K2 = 3
            K3 = 6
            K4 = 7
            GOTO 28
C           FACE 6
 26         K1 = 3
            K2 = 4
            K3 = 7
            K4 = 8
C           LES COORDONNEES DU BARYCENTRE DE LA FACE I
 28         XG = ( X(K1) + X(K2) + X(K3) + X(K4) ) / 4.
            YG = ( Y(K1) + Y(K2) + Y(K3) + Y(K4) ) / 4.
            ZG = ( Z(K1) + Z(K2) + Z(K3) + Z(K4) ) / 4.
            CALL SPUTTH('ECHA',NOREF(I),XG,YG,ZG,1,VAL)
            SURFAC(I)=VAL(1)
           END IF
         END IF
 20   CONTINUE
C
      CALL CRM3H1(X,Y,Z,SURFAC,LCPT,AE)
      INDICS = 1
      END
