      SUBROUTINE COORPF(IPF,GEO4,GEO5,GEO6,NPOI,NBRAR,NUAR,NCGF )
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : EXTRAIRE ET ORDONNER LES NUMEROS DES POINTS ( OU NOEUD )
C         D'UNE FACE D'UN ELEMENT FINI 3D
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE:
C  ------
C      IPF  : POINTEUR DANS GEO4 DE LA FACE CONSIDEREE
C      GEO4,GEO5,GEO6 : LA SD GEOM
C  SORTIE:
C  ------
C      NPOI  : NUMERO DES POINTS DE LA FACE ( ORDONNES SUIVANT LES
C              CONVENTION DE MODULEF MAIS PAS FORCEMENT DANS LE SENS
C              DIRECTE )
C      NBRAR : NOMBRE D'ARETES ( = NOMBRE DE POINTS )
C      NUAR  : NUMEROS DES ARETES
C      NCGF  : NUMERO DE CODE DE LA GEOMETRIE DE LA FACE CONSIDEREE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB   INRIA-JUILLET 1987
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION NPOI(*),GEO6(*),NUAR(*)
      INTEGER GEO4(*),GEO5(*)
C
  100 FORMAT (' %% ERREUR COORPF : CAS NON TRAITE .',/,
     +' NOMBRE D''ARETES = ',I2 )
C
      IMPRIM = IINFO('I')
      NBRAR = ABS(GEO4(ABS(IPF)+1))
C ----- BOUCLE SUR LES ARETES
      DO 10 J=1,NBRAR
         NUAGLO = GEO4(ABS(IPF)+J+1)
         NUAR(J) = ABS(NUAGLO)
         IF ( NUAGLO .GT. 0 ) THEN
            NPOI(J) = ABS(GEO5(3*(NUAGLO-1)+1))
         ELSE
            NPOI(J) = ABS(GEO5(3*(-NUAGLO-1)+2))
         ENDIF
   10 CONTINUE
C ----- RANGEMENT DES POINTS SUIVANT LA CONVENTION MODULEF
      IF ( NBRAR.EQ.3 ) THEN
         NCGF = 3
         P1 = 1
      ELSE IF (  NBRAR.EQ.6 ) THEN
         NCGF = 3
         CALL SWAPI ( NPOI(2),NPOI(5) )
         CALL SWAPI ( NPOI(2),NPOI(3) )
         CALL SWAPI ( NPOI(4),NPOI(5) )
         P1 = 0
      ELSE IF ( NBRAR.EQ.4 ) THEN
         NCGF = 4
         P1 = 1
      ELSE IF ( NBRAR.EQ.8 ) THEN
         NCGF = 4
         CALL SWAPI ( NPOI(7),NPOI(4) )
         CALL SWAPI ( NPOI(2),NPOI(5) )
         CALL SWAPI ( NPOI(7),NPOI(6) )
         CALL SWAPI ( NPOI(2),NPOI(3) )
         P1 = 0
      ELSE
         WRITE ( IMPRIM,100 ) NBRAR
         CALL ARRET(1)
      ENDIF
C
      IF ( P1 .EQ. 1 .AND. IPF.LT. 0 ) THEN
C        === ON INVERSE LES ARETES
         IF ( NCGF .EQ. 3 ) THEN
            CALL SWAPI( NPOI(1) , NPOI(3) )
            CALL SWAPI( NUAR(1) , NUAR(3) )
         ELSE
            CALL SWAPI( NPOI(1) , NPOI(4) )
            CALL SWAPI( NPOI(2) , NPOI(3) )
            CALL SWAPI( NUAR(1) , NUAR(3) )
            CALL SWAPI( NUAR(2) , NUAR(4) )
         ENDIF
      ENDIF
      END
