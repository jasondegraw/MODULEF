      INTEGER FUNCTION INTER2(IPF1,IPF2,GEO4)
C ======================================================================
C BUT : RETOURNE LE NUMERO DE L'ARETE INTERSECTION DES DEUX FACES
C       DESIGNEES DANS GEO4 PAR LEURS POINTEURS
C ======================================================================
C ENTREE :
C     IPF1 & IPF2 : POINTEUR DANS GEO4 DES DEUX FACES
C     GEO4
C SORTIE :
C    INTER2 : NUMERO DE L'ARETE INERSECTION DES 2 FACES
C ======================================================================
C    ARDESHIR GOLGOLAB INRIA MAI 1988
C ======================================================================
C
      INTEGER GEO4(*)
C
      NBRAR1 = ABS( GEO4(IPF1+1) )
      NBRAR2 = ABS( GEO4(IPF2+1) )
C
      DO 1 I = 1 , NBRAR1
         NUAR1 = ABS(GEO4(IPF1+I+1))
         DO 2 J = 1 , NBRAR2
            NUAR2 = ABS(GEO4(IPF2+1+J))
            IF ( NUAR1 .EQ. NUAR2 ) THEN
               INTER2 = NUAR1
               RETURN
            ENDIF
    2    CONTINUE
    1 CONTINUE
      INTER2=0
      CALL TILT
      END
