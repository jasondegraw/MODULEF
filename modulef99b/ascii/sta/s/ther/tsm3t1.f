      SUBROUTINE TSM3T1(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  NDSDE,NOREF,VOLUME,LVOLUM,SURFAC,LSURFA,NDSM,BE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCULE LES SECONDS MEMBRES ELEMENTAIRES DE L ELEMENT
C   ---    TETR M3T1
C   PARAMETRES D'ENTREE :  VOIR TS2P1D
C   -------------------
C  VOLUME : PUISSANCE VOLUMIQUE PRODUITE,VALEUR AU BARYCENTRE DE L ELEME
C  LVOLUM : DIMENSION DU TABLEAU VOLUME
C  SURFAC : TABLEAU A DOUBLE ENTREE
C  SOIT,SURFAC CONTIENT LA VALEUR DE LA TEMPERATURE DU FLUIDE BAIGNANT
C       LA FRONTIERE OU EST DONNEE LA CONDITION MIXTE
C      (VALEUR PRISE AU BARYCENTRE DE CHAQUE FACE DE L ELEMENT)
C  SOIT,SURFAC CONTIENT LA VALEUR DE LA TEMPERATURE IMPOSEE SUR LA
C       FRONTIERE OU EST DONNEE LA CONDITION DE DIRICHLET
C  LSURFA:LONGUEUR DU TABLEAU SURFAC SUR CHAQUE ARETE
C   PARAMETRE RESULTAT :
C   ------------------
C   BE : MATRICE ELEMENTAIRE DES SECONDS MEMBRES DE L ELEMENT
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DUPUY J M LAN189 PARIS JUILLET 1980
C   ....................................................................
      DOUBLE PRECISION VOLUME,SURFAC,BE,XK,A
      INTEGER          NOTEL(*),NDSDE,NOREF(*)
      DIMENSION VOLUME(NDSM,*),SURFAC(NDSM,*),BE(NDSM,*),X(*),Y(*),Z(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(6),XX(5),YY(5),
     +    ZZ(5),XD(4),YD(4),ZD(4),D1,D2,D3,D4,D,A(6),SENS(4),
     +    K1,K2,K3,XG,YG,ZG,VAL(948)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 4*NBREMO * NDSM
      NSTOC = -1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI=2
         LVOLUM=NBREMO*NDSM
         LSURFA=NBREMO*NDSM
         RETURN
      END IF
C     -- CALCUL DES SECONDS MEMBRES
      IF ( INDICS .LE. 0 ) THEN
         CALL SGNTET(X,Y,Z,XX,YY,ZZ,XD,YD,ZD,SENS)
      END IF
C
C     -- CALCUL DES SOURCES
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YG     = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         ZG     = ( Z(1) + Z(2) + Z(3) + Z(4) ) / 4.
         CALL SPUTTH('SOUR',NDSDE,XG,YG,ZG,NDSM,VAL)
         DO 15 I=1,NDSM
            VOLUME(I,1)=VAL(I)
 15      CONTINUE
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
            CALL SPUTTH('TEMP',NOREF(I),XG,YG,ZG,NDSM,VAL)
            DO 30 J=1,NDSM
               SURFAC(J,I)=VAL(J)
 30         CONTINUE
           END IF
         END IF
 20   CONTINUE
C
      DO 4 I=1,NDSM
         DO 5 J=1,4
            BE(I,J)=(SURFAC(I,J) -(1.D+06)*VOLUME(I,1))*SENS(J)
    5    CONTINUE
    4 CONTINUE
      END
