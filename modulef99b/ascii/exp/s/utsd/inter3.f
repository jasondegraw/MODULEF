      INTEGER FUNCTION INTER3(IPF1,IPF2,IPF3,GEO4,GEO5)
C ======================================================================
C BUT : RETOURNE LE NUMERO DU POINT INTERSECTION DES TROIS FACES
C       DESIGNEES DANS GEO4 PAR LEURS POINTEURS
C ======================================================================
C ENTREE :
C     IPF1 & IPF2 & IPF3: POINTEUR DANS GEO4 DES DEUX FACES
C     GEO4 ET GEO5
C SORTIE :
C    INTER2 : NUMERO DE L'ARETE INERSECTION DES 2 FACES
C ======================================================================
C    ARDESHIR GOLGOLAB INRIA MAI 1988
C ======================================================================
C
      INTEGER GEO4(*),GEO5(3,*),NUPOI(20,3),NPO(3),NUAR(20),BIDON(2)
C
      CALL COORPF(ABS(IPF1),GEO4,GEO5,BIDON,NUPOI(1,1),NPO(1),NUAR,NCGF)
      CALL COORPF(ABS(IPF2),GEO4,GEO5,BIDON,NUPOI(1,2),NPO(2),NUAR,NCGF)
      CALL COORPF(ABS(IPF3),GEO4,GEO5,BIDON,NUPOI(1,3),NPO(3),NUAR,NCGF)
C
      DO 1 I = 1 , NPO(1)
         DO 2 J = 1 , NPO(2)
            DO 3 K = 1 , NPO(3)
               IF ( NUPOI(I,1) .EQ. NUPOI(J,2) .AND.
     +              NUPOI(J,2) .EQ. NUPOI(K,3)        ) THEN
                  INTER3 = NUPOI(I,1)
                  RETURN
               ENDIF
    3       CONTINUE
    2    CONTINUE
    1 CONTINUE
      INTER3=0
      CALL TILT
      END
