      SUBROUTINE TSMQ10(NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,
     +                  SURF,LSURF,ARET,LARET,
     +                  NOREF,NDSM,BE)
C **********************************************************************
C    BUT:
C ************
C CALCULE LES SECONDS MEMBRES ELEMENTAIRES DE L ELEMENT QUADMQ10
C **********************************************************************
C PARAMETRES D ENTREE:
C *********************
C NOCAL:NO APPEL DU SP 1=>INITIALISATION DES CARACTERISTIQUES
C                         DE LA MATRICE DES SECONDS MEMBRES
C                         (NTYTA,NINDI,NSTOC,LSURF,LARET)
C NOTELF:OPTION DE TRAITEMENT DE L ELEMENT: >0 ISOTROPE,<0 ANISOTROPE
C NMMAST:NOMBRE DE MOTS DE LA MATRICE ELEMENTAIRE DES SECONDS MEMBRES
C NTYTA:TYPE DE LA MATRICE(5:REEL DOUBLE PRECISION)
C NINDI:NOMBRE D INDICES(1)
C NSTOC:CODE DE STOCKAGE (1:SYMETRIQUE,-1:NON SYMETRIQUE,0:DIAGONALE)
C X:ABSCISSE DES POINTS DE L ELEMENT
C Y:ORDONNEE DES POINTS DE L ELEMENT
C SURF:PUISSANCE VOLUMIQUE PRODUITE,VALEUR AU BARYCENTRE
C LSURF:NOMBRE DE MOTS DU TABLEAU SURF
C ARET:TABLEAU A DOUBLE ENTREE
C SOIT,ARET CONTIENT LA VALEUR DE LA TEMPERATURE DU FLUIDE BAIGNANT
C LA FRONTIERE OU EST DONNEE LA CONDITION MIXTE
C   (VALEUR PRISE AU MILIEU DE L ARETE)
C SOIT,ARET CONTIENT LA VALEUR DE LA TEMPERATURE IMPOSEE SUR LA
C FRONTIERE OU EST DONNEE LA CONDITION DE DIRICHLET
C   (VALEUR PRISE AU MILIEU DE L ARETE)
C LARET:NOMBRE DE MOTS DU TABLEAU ARET PAR ARETE
C
C PARAMETRE RESULTAT:
C *********************
C BE:MATRICE ELEMENTAIRE DES SECONDS MEMBRES DE L ELEMENT
C **********************************************************************
C PROGRAMMEUR DUPUY J M LAN198 JANVIER 1980
C **********************************************************************
C ......................................................................
      DOUBLE PRECISION SURF,ARET,BE,AA1,AA2,AA3,AA,BB,CC,D,DET,XK
      DIMENSION SURF(NDSM),ARET(NDSM,*),BE(NDSM,*),X(*),Y(*),
     +          NOREF(4),NOTELF(*)
      COMMON /THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(3),XX(4)
     +,YY(4),SENS(4),AA1(4),AA2(4),AA3(4),AA(3),BB(4),CC(3),
     +A,B,C,INT,D,DET,I,J,II,K,ZZ,D1,D2,D3,D4,VAL(935)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=4*NBREMO*NDSM
      NSTOC=-1
      IF(NOCAL.LE.1) THEN
C **********************************************************************
C ARACTERISTIQUES DU TABLEAU BE
C **********************************************************************
         NINDI=2
         LSURF=NBREMO*NDSM
         LARET=NBREMO*NDSM
         RETURN
      ENDIF
C **********************************************************************
C ALCUL DES SECONDS MEMBRES
C **********************************************************************
      IF(INDICA.NE.1) CALL SGNQUA(X,Y,XX,YY,SENS)
C
      IF (ABS(NOTELF(1)) .GE. 20) THEN
         CALL SPUTTH('SOUR', NDSDE,
     +               (X(1)+X(2)+X(3)+X(4))/4.,
     +               (Y(1)+Y(2)+Y(3)+Y(4))/4.,
     +               0., NDSM, VAL)
         DO 100 I = 1,NDSM
            SURF(I) = VAL(I)
  100    CONTINUE
      END IF
C
C ARETES 1, 2, 3 , 4
      DO 250 IARETE = 1,4
         IF( NOREF(IARETE) .GT. 0 ) THEN
            IF (ABS(NOTELF(IARETE+1)) .GE. 20) THEN
               CALL SPUTTH('TEMP', NOREF(IARETE),
     +                     (X(IARETE)+X(MOD(IARETE,4)+1))/2.,
     +                     (Y(IARETE)+Y(MOD(IARETE,4)+1))/2.,
     *                     0., NDSM, VAL)
               DO 200 I = 1,NDSM
                  ARET(I,IARETE) = VAL(I)
  200          CONTINUE
            ENDIF
         ENDIF
  250 CONTINUE
C
      DO4 I=1,NDSM
         DO 5 J=1,4
            BE(I,J)=(ARET(I,J)-(1.D+06)*SURF(I))*SENS(J)
    5    CONTINUE
    4 CONTINUE
      END
