      SUBROUTINE COCARF( NBVOL,NBF,NBFF,GEO3,GEO4,GEO5,LISTPO)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT ; CONSTRUIRE UNE LISTE DE CARACTERISTIQUES PAR FACE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE :
C ------
C     NBVOL  : NOMBRE DE VOLUMES
C     NBF    : NOMBRE DE FACE
C     NBFF   : NOMBRE DE FACES FRONTIERES
C     GEO3-4-5
C     NUMFAC : POINTEUR DANS GEO4 SUIVANT LA DISTANCE
C
C SORTIE :
C ------
C     LISTPO(NBFF) :  LISTE DE POINTEUR DANS GEO4
C                     LE POINTEUR POINTE SUR 'NBRAR' DANS GEO4
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB    INRIA AOUT-1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      INTEGER GEO3(*),GEO4(*),GEO5(*),LISTPO(*)
C
      IAGEO3 = 1
      INBFF = 0
C === ON COMMENCE PAR EXAMINER LES VOLUMES
      DO 1 I = 1 , NBVOL
      NBFE = GEO3(IAGEO3)
      DO 2 J = IAGEO3+1 , IAGEO3+NBFE
         IPF = ABS(GEO3(J))
         NBRAR = GEO4(IPF+1)
         IF ( NBRAR .GT. 0 ) THEN
C           --- FACE FRONTIERE : ON LA MET DANS LA LISTE
            INBFF = INBFF+1
            LISTPO(INBFF) = IPF + 1
            IF ( INBFF .EQ. NBFF ) GOTO 100
         ENDIF
    2 CONTINUE
C ---- PASSAGE AU VOLUME SUIVANT
      IAGEO3 = IAGEO3+NBFE+2
    1 CONTINUE
C ---- LISTE COMPLETE
  100 CONTINUE
      END
