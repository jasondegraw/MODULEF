      SUBROUTINE PR3Q1D(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,NFPOBA,LCPT,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C S.P. PR3Q1D : CALCUL DE LA RIGIDITE DE L ELEMENT HEXA PQ1D 
C -----------   PIEZO-ELASTIQUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER-TABLEAU
C NOCAL  :  1 POUR LE PREMIER PASSAGE, 2 ENSUITE
C NOTEL   : CODE D ISOTROPIE :   1 EXPRIME DANS LE SYSTEME X,Y,Z
C                              101 EXPRIME DANS LE SYSTEME X,Y,Z
C                                  MAIS AVEC PARTIE IMAGINAIRE
C                                2 A PASSER DANS UN AUTRE REPERE
C                              102 A PASSER DANS UN AUTRE REPERE
C                                  MAIS AVEC PARTIE IMAGINAIRE
C NTYTA  : TYPE DE LA MATRICE (5:REELLE DOUBLE PRECISION)
C NINDI  : NOMBRE D INDICES (1)
C NSTOC  : CODE DE STOCKAGE (1 SYMETRIQUE, -1 NON SYMETRIQUE , 0 DIAGONA
C X,Y,Z  : COORDONNEES DES POINTS DE L ELEMENT
C VOL    : MATRICE GENERALISEE D' ELASTICITE 
C LVOL   : NOMBRE DE MOTS DU TABLEAU VOL
C LCPT   : POUR NOCAL=2 NOMBRE D APPELS DE CE SOUS PROGRAMME
C PARAMETRES RESULTATS :
C ----------------------
C AE     : MATRICE DE RIGIDITE DE L ELEMENT
C          SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS ET DE LA GAUCHE
C          VERS LA DROITE EST STOCKEE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : TECHSONIC    1994         TEL : 93 74 94 71
C  ..................................................................
      DOUBLE PRECISION AE(*),VOL(*)
      DIMENSION M(*),X(*),Y(*),Z(*),NOTEL(*)
      DATA IATAB /0/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NTAB   = ICHAR4('3Q1G')
      IF (NOTEL(1).LT.100) THEN
         NMMAST = 528*NBREMO
      ELSE
         NMMAST = 528*NBREMO*2
      END IF

      NSTOC = 1

      IF(NOCAL-1) 1,1,2
    1 CONTINUE
         NINDI  = 1
         IF (NOTEL(1).EQ.1) THEN
            LVOL = 11*NBREMO
         ELSE IF (NOTEL(1).EQ.2) THEN
            LVOL = 45*NBREMO
         ELSE IF (NOTEL(1).EQ.101) THEN
            LVOL = 11*NBREMO*2
         ELSE IF (NOTEL(1).EQ.102) THEN
            LVOL = 45*2*NBREMO
         END IF
         RETURN
C
C     CALCUL DE LA RIGIDITE ELEMENTAIRE
C
    2 IF ( LCPT-1 ) 3,3,4
    3 CALL FINDEL(M,NTYTA,NTAB,IATAB,NFPOBA)
      GO TO 5
    4 CALL FINDIA(NTAB,IATAB)
      IF ( IATAB .LE. 0 ) GOTO 3
    5 NBPOLY = 8
      NPI    = 8
      NBPOLS = 4
      NPIS   = 4
      IAPOID = IATAB
      IAPOL  = IAPOID + NBREMO * ( NPI + NPIS )
      IADPOL = IAPOL  + NBREMO * ( NPI * NBPOLY + NPIS * NBPOLS )
      CALL PR3Q1X(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADPOL),VOL,NDSDE,
     +            X,Y,Z,NOTEL,AE)
      RETURN
      END
