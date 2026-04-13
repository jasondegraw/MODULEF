      FUNCTION LRNDL1(I,M,ND,NP1,NFNDL1)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : INITIALISER LES TABLEAUX DE LA FUNCTION NDL
C  --- NDL(I+1)=NO GLOBAL DU DERNIER DEGRE DE LIBERTE ASSOCIE AU NOEUD I
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  I     : NO DONT ON VEUT NDL(I)
C  ND    : NBRE DE D.L DE CHAQUE NOEUD , 0 SINON
C  NP1   : NBRE TOTAL DE NOEUDS +1
C  NFNDL1: INDICATEUR DE SUPPORT DE LA S.D NDL1
C
C  3 VERSIONS POSSIBLES  1 : FORMULE A PARTIR DE ND (ETIQUETTE 21)
C  --------------------  2 : RECHERCHE DANS LE TABLEAU NDL1 RESIDANT EN
C                            MEMOIRE CENTRALE (ETIQUETTE 22)
C                        3 : RECHERCHE SUR FICHIER
C  LA VERSION 3 RECHERCHE L ENREGISTREMENT CONTENANT NDL(I) , LE LIT ET
C  RENVOIE A L ETIQUETTE 24
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS OCTOBRE 1976
C  MODIFICATION AOUT 90 ++
C  ....................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      COMMON/COMNDL/I1,NDND,IA1,NFNDL,N1,N2
 100  FORMAT(' %% ERREUR LRNDL1 : TABLEAU NDL1 NON EN MEMOIRE CENTRALE',
     +       ' ND = 0 NFNDL1 = 0 AU LIEU D ETRE > 0'/)
 110  FORMAT(' %% ERREUR LRNDL1 : NNPSEG = 0 ET NFNDL1 < OU = A ZERO')
C
      IMPRIM = IINFO('I')
C
      NDND  = ND
      NFNDL = NFNDL1
      IF (ND.GT.0) THEN
         I1     = 1
         LRNDL1 = NDL(I)
         RETURN
      ENDIF
C
C     LE NOMBRE DE D.L N EST PAS CONSTANT EN TOUS LES NOEUDS
C
      IF (NNPSEG.EQ.0) THEN
         IF (NFNDL1.LE.0) THEN
            WRITE (IMPRIM,110)
            CALL ARRET(110)
         ENDIF
         REWIND NFNDL1
         READ (NFNDL1)
         READ (NFNDL1) LE
         NNPSEG = LE -1
      ENDIF
      NN1 = NNPSEG + 1
      IF (NN1-NP1.GE.0) THEN
C
C        1 SEUL SEGMENT
C
         NN1 = NP1
         I1  = 2
      ELSE
C
C        PLUSIEURS SEGMENTS
C
         I1  = 3
      ENDIF
C
C     LE TABLEAU NDL1 EST A RETROUVER
C
      LNDL1 = NN1
      CALL READRE(1,CHAR4(NNDL1),IANDL1,LNDL1,M,N)
      IA1 = IANDL1-1
      IF (N.EQ.0 .OR. I1.NE.2) THEN
C
C        LE TABLEAU NDL1 N EST PAS PRESENT EN MEMOIRE CENTRALE
C
         IF (NFNDL1.LE.0) THEN
            WRITE (IMPRIM,100)
            STOP
         ENDIF
C
         REWIND NFNDL1
         LE  = 31
         CALL READRE(4,'NDL0',IA1,LE,M,LL)
         READ (NFNDL1) LE,(M(IA1-1+K),K=1,31)
         CALL TUER('NDL0',M)
         NENDL1 = 2
         IA1    = IANDL1-1
         READ (NFNDL1) LE,(M(IA1+K),K=1,LE)
         N1 = 1
         N2 = NN1  
      ENDIF
         LRNDL1 = NDL(I)
      END
