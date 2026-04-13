      SUBROUTINE TSM3H1(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +NDSDE,NOREF,VOLUME,LVOLUM,SURFAC,LSURFA,NDSM,BE)
C **********************************************************************
C    BUT:  
C ************
C CALCULE LES SECONDS MEMBRES ELEMENTAIRES DE L ELEMENT HEXA M3H1
C **********************************************************************
C PARAMETRES D ENTREE:
C *********************
C NOCAL:NO APPEL DU SP 1=>INITIALISATION DES CARACTERISTIQUES
C                         DE LA MATRICE DES SECONDS MEMBRES
C                         (NTYTA,NINDI,NSTOC,LSURFA,LARETE)
C NOTEL:OPTION DE TRAITEMENT DE L ELEMENT: >0 ISOTROPE,<0 ANISOTROPE
C NMMAST:NOMBRE DE MOTS DE LA MATRICE ELEMENTAIRE DES SECONDS MEMBRES
C NTYTA:TYPE DE LA MATRICE(2:REEL)
C NINDI:NOMBRE D INDICES(1)
C NSTOC:CODE DE STOCKAGE (1:SYMETRIQUE,-1:NON SYMETRIQUE,0:DIAGONALE)
C X:ABSCISSE DES POINTS DE L ELEMENT
C Y:ORDONNEE DES POINTS DE L ELEMENT
C Z:COTE DES POINTS DE L ELEMENT
C VOLUME:PUISSANCE VOLUMIQUE PRODUITE,VALEUR AU BARYCENTRE DE L ELEMENT
C LVOLUM:DIMENSION DU TABLEAU VOLUME
C SURFAC:TABLEAU A DOUBLE ENTREE
C SOIT,SURFAC CONTIENT LA VALEUR DE LA TEMPERATURE DU FLUIDE BAIGNANT
C LA FRONTIERE OU EST DONNEE LA CONDITION MIXTE
C (VALEUR PRISE AU BARYCENTRE DE CHAQUE FACE DE L ELEMENT)
C SOIT,SURFAC CONTIENT LA VALEUR DE LA TEMPERATURE IMPOSEE SUR LA
C FRONTIERE OU EST DONNEE LA CONDITION DE DIRICHLET
C LSURFA:LONGUEUR DU TABLEAU SURFAC SUR CHAQUE ARETE
C PARAMETRE RESULTAT:
C *********************
C BE:MATRICE ELEMENTAIRE DES SECONDS MEMBRES DE L ELEMENT
C **********************************************************************
C PROGRAMMEUR DUPUY J M LAN189 PARIS JUILLET 1980
C ......................................................................
      DOUBLE PRECISION XK,AA,BB,DD,XD1,XD2,XD3,DET,AB
     +,BE,SURFAC,VOLUME,PFB,PB4
      INTEGER          NOTEL(*),NDSDE,NOREF(*)
      DIMENSION X(*),Y(*),Z(*),SURFAC(NDSM,*),VOLUME(NDSM,*),BE(NDSM,*)
      COMMON/THELA0/INDICV,INDICS,INDICP(8),XK(6),AA(3,10),BB(3,16)
     +,DD(3,3),XD1,XD2,XD3,DET,AB(6),PFB(8,21),PB4(8,16),
     +XX(12),YY(12),ZZ(12),XD(9),SENS(6),I,J,XNT(3),VAL(160)
C
C **************************************************
C CARACTERISTIQUES DU TABLEAU BE
C **************************************************
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=6*NBREMO*NDSM
      NSTOC=-1
      IF(NOCAL-1) 1,1,2
    1 NINDI=2
      LVOLUM=NBREMO*NDSM
      LSURFA=NBREMO*NDSM
      RETURN
C ***************************************************
C CALCUL DES SECONDS MEMBRES
C ***************************************************
    2 IF(INDICS.NE.1 ) THEN
         CALL SGNHEX(X,Y,Z,XD,SENS)
      ENDIF
C
C     -- CALCUL DES SOURCES
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XG     = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8) ) / 8.
         YG     = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8) ) / 8.
         ZG     = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8) ) / 8.
         CALL SPUTTH('SOUR',NDSDE,XG,YG,ZG,NDSM,VAL)
         DO 15 I=1,NDSM
            VOLUME(I,1) = VAL(I)
 15      CONTINUE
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
            CALL SPUTTH('TEMP',NOREF(I),XG,YG,ZG,NDSM,VAL)
            DO 30 J=1,NDSM
               SURFAC(J,I)=VAL(J)
 30         CONTINUE
           END IF
         END IF
 20   CONTINUE
C
      DO4 I=1,NDSM
               DO5 J=1,6
               BE(I,J)=SURFAC(I,J)-(1.D+06)*VOLUME(I,1)
               BE(I,J)=BE(I,J)*SENS(J)
    5          CONTINUE
    4 CONTINUE
      END
