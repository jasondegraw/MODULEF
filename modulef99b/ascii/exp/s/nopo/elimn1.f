      SUBROUTINE ELIMN1(NDIM,NOP2,NOP2S,NOP4,NOP4S,NOP5,NOP5S,POINT,
     +                  LISTE,NBRE,L4S,L5S)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ELIMINER UNE LISTE D'ELEMENTS DANS UNE NOPO
C ---
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C ---------------------
C NOP2,NOP4,NOP5 : TABLEAUX DE LA S.D. NOPO
C NOP2S,NOP4S,NOP5S : TABLEAUX MODIFIES DE LA S.D. NOPO
C POINT : TABLEAU DE RENUMEROTATION DES NOEUDS
C LISTE : TABLEAU DES ELEMENTS A SUPPRIMER
C NBRE : NBRE DE NOEUDS
C NDIM : DIMENSION DE L'ESPACE
C L4S : LONGUEUR DU TABLEAU NOP4S
C L5S : LONGUEUR DU TABLEAU NOP5S
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEURS : MODULEF ESIEA
C .....................................................................
        INTEGER NOP5(*),NOP5S(*),NOP2(*),NOP2S(*),POINT(*),LISTE(NBRE),
     +          L4S,L5S
        REAL NOP4(NDIM,*),NOP4S(NDIM,*)
C
   99   FORMAT(' %% ERREUR ELIMN1 : CAS NON TRAITE'/)
  100   FORMAT(' ** WARNING ELIMN1 : NOEUD ',I4,' ELIMINE'/)
        IMPRIM = IINFO('IMPRIMANTE')
C ----- LECTURE DE LA GEOMETRIE DU MAILLAGE ------
        NDIM   = NOP2(1)
        NE     = NOP2(5)
        NEPO   = NOP2(6)
        NSEG   = NOP2(7)
        NTRI   = NOP2(8)
        NQUA   = NOP2(9)
        NTET   = NOP2(10)
        NPENT  = NOP2(11)
        NHEX   = NOP2(12)
        NSUP   = NOP2(13)
C        NOE    = NOP2(15)
        NP     = NOP2(22)
C        NTYCOO = NOP2(23)
C ----- INITIALISATIONS -----
        IA = 0
        N  = 0
        IL = 1
        NES = NE
        NSEGS = NSEG
        NTRIS = NTRI
        NQUAS = NQUA
        NPENTS = NPENT
        NSUPS = NSUP
        NHEXS = NHEX
        NTETS = NTET
        IAS = 0
        LPGDN = 0
        DO 10 II = 1,NP
           POINT(II) = 0
   10   CONTINUE
C ----- LECTURE DES ELEMENTS DU MAILLAGE -----
        DO 20 I = 1,NE
           IA = IA + 1
           IEL = LISTE(IL)
           NCGE = NOP5(IA)
           IF (I .NE. IEL) THEN
              IAS = IAS + 1
              NOP5S(IAS) = NCGE
              IA = IA + 1
              IAS = IAS + 1
              NMAE = NOP5(IA)
              NOP5S(IAS) = NMAE
              IA  = IA + 1
              IAS = IAS + 1
              NDSDE = NOP5(IA)
              NOP5S(IAS) = NDSDE
              IA = IA + 1
              IAS = IAS + 1
              NNO = NOP5(IA)
              NOP5S(IAS) = NNO
              LMIN = 100000
              LMAX = 0
              DO 30 J = 1,NNO
                 IA = IA +1
                 IAS = IAS + 1
                 ISOM = NOP5(IA)
                 NOP5S(IAS) = ISOM
                 IF (POINT(ISOM) .EQ. 0) THEN
                    N = N + 1
                    POINT(ISOM) = N
                    NOP5S(IAS) = N
                 ELSE
                    NOP5S(IAS) = POINT(ISOM)
                 END IF
                 IF (LMIN .GT. NOP5S(IAS)) LMIN = NOP5S(IAS)
                 IF (LMAX .LT. NOP5S(IAS)) LMAX = NOP5S(IAS)
   30         CONTINUE
              IF (LPGDN .LT. (LMAX-LMIN+1)) LPGDN = LMAX - LMIN + 1
              IF (NMAE .NE. 0) THEN
                 IA = IA + 1
                 INING = NOP5(IA)
                 IAS = IAS + 1
                 NOP5S(IAS) = INING
                 DO 40 K = 2,NMAE
                    IA = IA + 1
                    IAS = IAS + 1
                    NOP5S(IAS) = NOP5(IA)
  40            CONTINUE
              END IF
           ELSE
              IL = IL + 1
              IL = MIN(IL,NBRE)
              IA = IA + 1
              NMAE = NOP5(IA)
              IA = IA + 2
              NNO = NOP5(IA)
              IA = IA + NNO
              IF (NMAE .NE. 0) THEN
                 IA = IA + NMAE
              ENDIF
              NES = NES - 1
              IF (NCGE .EQ. 1) THEN
                 NOP2S(6) = NEPO
              ELSE IF (NCGE .EQ. 2) THEN
                      NSEGS = NSEGS - 1
              ELSE IF (NCGE .EQ. 3) THEN
                      NTRIS = NTRIS - 1
              ELSE IF (NCGE .EQ. 4) THEN
                      NQUAS = NQUAS - 1
              ELSE IF (NCGE .EQ. 5) THEN
                      NTETS = NTETS - 1
              ELSE IF (NCGE .EQ. 6) THEN
                      NPENTS = NPENTS - 1
              ELSE IF (NCGE .EQ. 7) THEN
                      NHEXS = NHEXS - 1
              ELSE IF (NCGE .EQ. 8) THEN
                      NSUPS = NSUPS - 1
              ELSE
                 WRITE(IMPRIM,99)
              ENDIF
           ENDIF
   20   CONTINUE
C ----- REMPLISSAGE DU TABLEAU NOP4S DES COORDONNEES DES ELEMENTS -----
        DO 50 L = 1,NP
           IF (POINT(L) .NE. 0) THEN
              DO 60 K = 1,NDIM
                 NOP4S(K,POINT(L)) = NOP4(K,L)
   60         CONTINUE
           ELSE
              WRITE(IMPRIM,100) L
           ENDIF
   50    CONTINUE
C ----- REMPLISSAGE DU TABLEAU NOP2S DE LA GEOMETRIE DU MAILLAGE ------
        NOP2S(1)  = NDIM
        NOP2S(5)  = NES
        NOP2S(6)  = NEPO
        NOP2S(7)  = NSEGS
        NOP2S(8)  = NTRIS
        NOP2S(9)  = NQUAS
        NOP2S(10) = NTETS
        NOP2S(11) = NPENTS
        NOP2S(12) = NHEXS
        NOP2S(13) = NSUPS
        NOP2S(15) = N
        NOP2S(22) = N
        NOP2S(24) = LPGDN
        NOP2S(26) = IAS
        L4S       = NDIM * N
        L5S       = IAS
C
        END
