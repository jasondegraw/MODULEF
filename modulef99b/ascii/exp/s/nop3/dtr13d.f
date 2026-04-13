      SUBROUTINE DTR13D (M,NCNOPE,NCNOPS,OPTION)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. DTR13D
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ALGORITHME POUR DECOUPER UNE MAILLAGE ELEMENTS 3D TETRAEDRES ,
C  ---   PENTAEDRES , HEXAEDRES EN TETRAEDRE SANS AJOUTER DE POINT AU
C        MAILLAGE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES EN ENTRE :
C   M(*)       : SUPER TABLEAU
C   NCNOPE : COMMON ASSOCIE A LA SD NOPO ENTREE.
C   OPTION     : SI = 5 ON ESSAYE DE DECOUPER EN 5 LES HEXAEDRES
C  PARAMETRES EN SORTIE
C   NCNOPS : COMMON ASSOCIE A LA SD NOPO SORTIE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT INRIA
C                MODIFIER 4/1886
C   RAJOUT DES QUADRANGLES -> TRIANGLES    TECHSONIC 1994
C ......................................................................
      INTEGER NCNOPE(3,0:5),NCNOPS(3,0:5),M(*),OPTION
      INTEGER PPNO5
      INTEGER PNO0E,PNO1E,PNO2E,PNO3E,PNO4E,PNO5E,PNOPOE
      INTEGER PNO0S,PNO1S,PNO2S,PNO3S,PNO4S,PNO5S,PNOPOS
      CHARACTER*4 NO0S,NO1S,NO2S,NO3S,NO4S,NO5S,CHAR4
      IMPRIM = IINFO('I')
      NO0S=CHAR4(NCNOPS(1,0))
      NO1S=CHAR4(NCNOPS(1,1))
      NO2S=CHAR4(NCNOPS(1,2))
      NO3S=CHAR4(NCNOPS(1,3))
      NO4S=CHAR4(NCNOPS(1,4))
      NO5S=CHAR4(NCNOPS(1,5))
C      PNO0E=NCNOPE(2,0)
      PNO1E=NCNOPE(2,1)
      PNO2E=NCNOPE(2,2)
      PNO3E=NCNOPE(2,3)
      PNO4E=NCNOPE(2,4)
      PNO5E=NCNOPE(2,5)
      NE    = M( PNO2E +  4 )
      NTRI  = M( PNO2E +  7 )
      NQUA  = M( PNO2E +  8 )
C      NTET  = M( PNO2E +  9 )
      NPEN  = M( PNO2E + 10 )
      NHEX  = M( PNO2E + 11 )
      NSUP  = M( PNO2E + 12 )
      NS    = M( PNO2E + 21 )
      IF(M( PNO2E + 3) .NE.1) THEN
        WRITE(IMPRIM,*)' LES POINTS ET LES NOEUDS DE LA TRIANGULATION'
     +  ,' NE SONT PAS CONFONDUS ; L''ALGORITHME N''EST PAS APPLICABLE.'
        WRITE(IMPRIM,*)' FATAL ERREUR DTRI3D STOP!'
        CALL ARRET(84)
        STOP 'DTRI3D'
      END IF
      IF(NSUP.NE.0) THEN
        WRITE(IMPRIM,*)' DTRI3D : LE NOMBRE DE ',
     +        'SUPER ELEMENTS N''EST PAS NUL '
        WRITE(IMPRIM,*) ' NSUP = ',NSUP
        WRITE(IMPRIM,*)' FATAL ERREUR DANS DTRI3D STOP!'
        CALL ARRET(84)
        STOP 'DTRI3D'
      END IF
      IF(NPEN+NHEX+NQUA.EQ.0) THEN
C ......................................................................
C       PAS DE DECOUP DE FACE => NOPO ENTRE = NOPO DE SORTIE
        DO 10 I=0,5
C                     M,  NOM             ,LONGUEUR , TYPE,POINTEUR
         CALL CHERCH (M,CHAR4(NCNOPE(1,I)),NCNOPS(3,I),ITY,PNOPOE)
         IF(PNOPOE.GT.0) THEN
           CALL ALLOUE (M,CHAR4(NCNOPS(1,I)),NCNOPS(3,I),ITY,PNOPOS)
           NCNOPS(2,I) = PNOPOS
           CALL TRTATA(M(PNOPOE),M(PNOPOS),NCNOPS(3,I))
         ENDIF
   10   CONTINUE
        RETURN
C ......................................................................
      END IF
C
C -----------------TABLEAU 5--------------------------------------------
C
      CALL ALLMAX (M,NO5S,LNO5S,1,PNO5S)
      CALL CRNO5D (M(PNO5E),NE,M(PNO5S),LNO5S,NES,NEST,NEFS,OPTION)
      CALL AJUSTE (M,NO5S,LNO5S)
C
C -----------------TABLEAU 2 (GENERALITEES)----------------------------
C
      LNO2S=27
      CALL ALLOUE (M,NO2S,LNO2S,1,PNO2S)
      NELTTT = NES + NEST
      LPGDNS=LPGDN(M(PNO5S),NELTTT,1)
      CALL CRNO2D (M(PNO2E),M(PNO2S),NES,NEST,NEFS,LPGDNS,LNO5S)
C
C -----------------TABLEAU 4 (COORDONNEES)-----------------------------
C
      LNO4S=NS*3
      CALL ALLOUE (M,NO4S,LNO4S,1,PNO4S)
      DO 20 I=0,LNO4S-1
       M(PNO4S+I)=M(PNO4E+I)
   20 CONTINUE
C
C -----------------TABLEAU 0 ------------------------------------------
C
      LNO0S=32
      CALL ALLOUE (M,NO0S,LNO0S,1,PNO0S)
      DO 30 I=0,LNO0S-1
       M(PNO0S+I)=M(NCNOPE(2,0)+I)
   30 CONTINUE
C
C -----------------TABLEAU 1 (TABLEAU ASSOICES)------------------------
      NTACM=M(PNO0S+31)
      IF(NTACM.GT.0) THEN
        LNO1S=22*NTACM
        CALL ALLOUE(M,NO1S,LNO1S,1,PNO1S)
        CALL TRTATA(M(PNO1E),M(PNO1S),LNO1S)
      ELSE
        PNO1S=0
        LNO1S=0
      END IF
C -----------------TABLEAU 3 (ELEMENTS GROSSIERS)----------------------
      NBEGM=M(PNO2S+24)
      IF(NBEGM.GT.0) THEN
        LNO3S=NBEGM
        CALL ALLOUE (M,NO3S,LNO3S,1,PNO3S)
        CALL TRTATA (M(PNO3E),M(PNO3S),LNO3S)
      ELSE
        PNO3S=0
        LNO3S=0
      END IF
C -----------------------------------------
      NCNOPS(2,0) =PNO0S
      NCNOPS(2,1) =PNO1S
      NCNOPS(2,2) =PNO2S
      NCNOPS(2,3) =PNO3S
      NCNOPS(2,4) =PNO4S
      NCNOPS(2,5) =PNO5S
      NCNOPS(3,0) =LNO0S
      NCNOPS(3,1) =LNO1S
      NCNOPS(3,2) =LNO2S
      NCNOPS(3,3) =LNO3S
      NCNOPS(3,4) =LNO4S
      NCNOPS(3,5) =LNO5S
      END
