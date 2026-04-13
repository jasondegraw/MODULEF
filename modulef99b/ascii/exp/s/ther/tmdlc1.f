         SUBROUTINE TMDLC1(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                     NDSDE,X,Y,SUR,LSUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE THERMIQUE
C   ---   PLEINE  .
C   PARAMETRES D''ENTREE :
C   --------------------
C   NOCAL  : 1 POUR LE PREMIER PASSAGE,INITIALISATIONS A FAIRE, 2 SINON
C   NOTELM : 1 ISOTROPE MATRICE DE MASSE PLEINE     ( + 20 )
C            2 ISOTROPE MATRICE DE MASSE DIAGONALE  ( + 20 )
C            < 0  ANISOTROPE                        ( - 20 )
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE MASSE
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE SES INDICES
C   NSTOC  : > 0 MATRICE SYMETRIQUE
C            = 0         DIAGONALE
C            < 0         NON SYMETRIQUE
C   NDSDE  : NUMERO DE SOUS-DOMAINE DE L''ELEMENT
C   X,Y    : COORDONNEES DES POINTS DE  L''ELEMENT
C   SUR    : TABLEAU CONTENANT LES DONNEES SURFACIQUES
C   LSUR   : LONGUEUR DE SUR ( EN MOTS ) .
C   PARAMETRE RESULTAT :
C   -------------------
C   AE    :  MATRICE DE MASSE PLEINE .
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : THIERRY DUMONT /LAN LYON1/JANVIER 1991/
C  ....................................................................
      DIMENSION AE(3,3),X(*),Y(*),SUR(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,DELTA,
     $          AM(3,3),DW(3,2),HMAX,G(3,3),SVITS(6),RESTE(982)
C
      NMMAST = 9
      NSTOC  = -1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 2
         LSUR   = 7
         RETURN
      END IF
      IF ( INDICS .LE. 0 ) THEN
           IF( ABS(NOTELM(1)) .GE. 20 ) THEN
                LONG=2
                N=0
                DO 10 I=1,3
                 CALL SPUTTH('VITE',NDSDE,X(I),Y(I),N,LONG,SUR(2*I-1))
10              CONTINUE
                CALL SCOPY(6,SUR,1,SVITS,1)
           ENDIF
           CALL TXDLC1(X,Y,SUR)
      END IF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = ( X(1) + X(2) + X(3) ) / 3.
         YG = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG = 1
         N    = 0
         CALL SPUTTH('CAPA',NDSDE,XG,YG,N,LONG,SUR(7))
      END IF
*-----TERMES HABITUELS :
      CALL SCOPY(9,AM,1,AE,1)
*-----TERMES "UPWIND" :
      DO 50 I=1,3
           DO 60 J=1,3
                AE(J,I)=AE(J,I)+HMAX*G(I,J)
60         CONTINUE
50    CONTINUE
*
      CALL SSCAL(9,SUR(7),AE,1)
*
      END
