      SUBROUTINE ASMAPS(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFMUAS,NIMUAS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      MODULE ASMAPS
C                      -------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ASSEMBLAGE DE LA MATRICE GLOBALE A PARTIR DES NE TABLEAUX NOT
C ----- DE LA S.D.E TAE
C       VERSION TABLEAU MUA5 SUR MEMOIRE SECONDAIRE (M.S.) EN ACCES
C       DIRECT NFMUAS < 0
C
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER-TABLEAU DE TRAVAIL
C NOT    : NO DU TABLEAU A ASSEMBLER,ASSOCIE A CHAQUE ELEMENT
C NFTAE  : NO FICHIER DE LA S.D.E TAE  ICI TOUJOURS > 0
C NITAE  : NIVEAU DE LA S.D.E TAE
C NFNDL1 : NO FICHIER DE LA S.D.E NDL1 (>=0)
C NINDL1 : NIVEAU DE LA S.D.E NDL1
C NFMUA  : NO FICHIER DE LA S.D.E MUA (<0)
C NIMUA  : NIVEAU DE LA S.D.E MUA
C NFMUAS : NO FICHIER DE LA S.D.S MUA (<0)
C NIMUAS : NIVEAU DE LA S.D.S MUA
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN 189 ET IRIA PARIS NOVEMBRE  1979
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZMUA(19),NZTAE(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)
      COMMON/ALTAE/NETAE,NTAE0,IATAE0,LTAE0,NTAE1,IATAE1,LTAE1,
     +                   NTAE2,IATAE2,LTAE2,NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,NTAE5,IATAE5,LTAE5,
     +                   NTAE6,IATAE6,LTAE6
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU  ,IAMU  ,LMU  ,NA   ,IAA   ,LA
      EQUIVALENCE (NEMUA,NZMUA(1)) , (NETAE,NZTAE(1))
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NOT,NFTAE,NITAE,
     +                NFNDL1,NINDL1,NFMUA,NIMUA,NFMUAS,NIMUAS
C
C     RESTAURATION DE LA S.D.E. TAE
C     -----------------------------
      IF ( NFTAE .LE. 0 ) THEN
         WRITE (IMPRIM,120)
         STOP
      END IF
C
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,I,LE)
C
      NE      = M(IATAE2)
      NOE1    = M(IATAE2+1)+1
      NTACE   = M(IATAE2+2)
      NNOMAX  = M(IATAE2+3)
      ND      = M(IATAE2+4)
      NDLMAX  = M(IATAE2+5)
C
C     RESTAURATION DE LA S.D.E NDL1
C     -----------------------------
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     RESTAURATION DE LA S.D.E MUA .
C     ---------------------------- .
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
C
      NCODST = M(IAMUA2+5)
      NBLOC = M(IAMUA2+1)
C      LMU1 = NTDL+1     OPTIM
C      IF(NCODST.EQ.0) LMU1 = 2     OPTIM
C
C     COMPATIBILITE DES DONNEES
C     -------------------------
      I = 4*(NOT-1)
C      NMNST = M(IATAE4+I)    OPTIM
      NTYT  = M(IATAE4+I+1)
      NINDI = M(IATAE4+I+2)
      NCODE = M(IATAE4+I+3)
      CALL TYPMOT(NTYT,NBREMO)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,140) NOT,NINDI,NCODE,NCODST
      IF(NINDI.EQ.1 .AND. NCODST.GT.0 .AND. NCODE.GT.0) GOTO 23
      IF(NINDI.EQ.1 .AND. NCODST.EQ.0 .AND. NCODE.EQ.0) GOTO 23
      IF(NINDI.EQ.2 .AND. NCODST.EQ.-1.AND. NCODE.LT.0) GOTO 23
      IF(NINDI.EQ.1 .AND. NCODST.EQ. 1.AND. NCODE.EQ.0) GOTO 24
      WRITE (IMPRIM,130) NINDI,NCODE,NCODST
      STOP
C
C     LA MATRICE INITIALEMENT DIAGONALE A L ASSEMBLAGE SUBIT ENSUITE
C     DES C.L. EN RELATION LINEAIRE LA RENDANT NON DIAGONALE
C
   24 NCODST = 4
C
C     COPIE DE LA S.D.E MUA EN S.D.S MUA SI NIVEAUX DIFFERENTS
C     --------------------------------------------------------
   23 IF ( NIMUA .NE. NIMUAS ) THEN
      CALL COPISD(M,'MUA ',5,NIMUA,NCMUA,ICMUA,NIMUAS,NCMUAS,ICMUAS)
      CALL INICSD(M,'MUA ',NIMUAS,NZMUA,19,NCMUAS,ICMUAS)
      ELSE
         NCMUAS = NCMUA
         ICMUAS = ICMUA
      END IF
C
C     ASSEMBLAGE DE A MATRICE PROFIL EN MEMOIRE  SECONDAIRE
C     -------------------------------------------------------
      M(IAMUA0+30) = 1
      IF ( NCODST .LT. 0 ) THEN
C
C        NCODST NON EGAL A  0 OU 1 INTERDIT
C
         WRITE (IMPRIM,170) NCODST
         STOP
      END IF
      IPROT = 0
      CALL OUVDIR(-NFMUAS,NBPAGE,LPAGE,I,IPROT,M)
      M(IAMUA2+3) = LPAGE
      LA = MAX(LPAGE,LA)
      CALL READRE(NTYT,CHAR4(NA),IAA,LA,M,LE)
      M(IAMUA2+11) = 1
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,NZMUA,19,NCMUAS,ICMUAS,
     +                    I)
C
C     ADRESSAGE DES TABLEAUX AUXILIAIRES
C
      IAMP = 0
      NMP = INCANO(':PPP',NUMPAG,4)
      CALL READRE(1,CHAR4(NMP),IAMP,NNOMAX*NDLMAX,M,LE)
      IANODL = 0
      NNODL = INCANO(':NOD',NUMPAG,4)
      CALL READRE(1,CHAR4(NNODL),IANODL,NNOMAX*NDLMAX,M,LE)
C
C     INITIALISATION DES TABLEAUX DE GESTION DE LA MEMOIRE PAGINEE
C
      NBMAPA = NBLOC
      NUMPAG = 1
      CALL INITMP(M,NUMPAG,NBMAPA,LPAGE,NTYT,CHAR4(NA),IAA,IMPRE,
     +            N,IANPAG)
C
C     ASSEMBLAGE SYMETRIQUE SEUL PERMIS AVEC NFMUAS<0
C     -----------------------------------------------
      IF ( NBREMO .EQ. 1 ) THEN
      CALL ACAP1R(M,M,M(IAMU),M(IATAE5),M(IANODL),M(IATAE6),NCODST,
     +NFTAE,NOT,NETAE,NTACE,NE,NBLOC,M(IAMUA3),N,M(IANPAG+2*NBMAPA),
     +M(IANPAG+NBMAPA),LPAGE,NFMUAS,NEMUA,M(IAMP))
      ELSE
      CALL ACAP1D(M,M,M(IAMU),M(IATAE5),M(IANODL),M(IATAE6),NCODST,
     +NFTAE,NOT,NETAE,NTACE,NE,NBLOC,M(IAMUA3),N,M(IANPAG+2*NBMAPA),
     +M(IANPAG+NBMAPA),LPAGE,NFMUAS,NEMUA,M(IAMP))
      END IF
C
C     DESTRUCTION DES TABLEAUX AUXILIAIRES FERMETURE DES FICHIERS
C     -----------------------------------------------------------
      CALL TUER(CHAR4(NMP),M)
      CALL TUER(CHAR4(NNODL),M)
      IF(N.LE.1) GOTO 73
      N = N-1
      DO 74 I = 1,N
         CALL TUER(CHAR4(M(IANPAG+I)),M)
   74 CONTINUE
   73 NUMPAG = INCANO(':MPZ',NUMPAG,3)
      CALL TUER(CHAR4(NUMPAG),M)
C
      IF(IABS(IMPRE).LT.3) GOTO 3
      I = LMUA0 + LMUA1 + LMUA2 + LMUA3 + LMU + LA
      WRITE (IMPRIM,160) I
C
    3 CONTINUE
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE ASMAPS : ',20A4)                       #GB
C 110 FORMAT(' ARRAY TAE TO ASSEMBLE        (NOT) :',I6,/,              #GB
C    +       ' I.D.S. TAE      (NFTAE AND NITAE ) : ',2I6,/,            #GB
C    +       ' O.D.S. NDL1    (NFNDL1 AND NINDL1) : ',2I6,/,            #GB
C    +       ' O.D.S. MUA     (NFMUAE AND NIMUAE) : ',2I6,/,            #GB
C    +       ' O.D.S. MUA     (NFMUAS AND NIMUAS) : ',2I6,/)            #GB
C 120 FORMAT(/' %% ERROR ASMAPS : NFTAE MUST BE POSITIVE')              #GB
C 130 FORMAT(/' %% ERROR ASMAPS : NUMBER OF INDICES OF ELEMENT ARRAY ', #GB
C    +'ON TAE ',I6,/,5X,' STORAGE CODE ',I6,/,                          #GB
C    +5X,' PROCESSING CODE ',I6,/,                                      #GB
C    +20X,' THESE VALUES ARE INCOMPATIBLE'/)                            #GB
C 140 FORMAT(' ASSEMBLY OF ELEMENT ARRAY ',I4,' WITH ',I4,' INDEX(CES)',#GB
C    + /,'  WITH STORAGE CODE ',I4,//,                                  #GB
C    +   ' STORAGE CODE OF GLOBAL MATRIX ',I6/)                         #GB
C 160 FORMAT(' NUMBER OF WORDS IN MAIN MEMORY OF MUA ',I6,/)            #GB
C 150 FORMAT(' END OF MODULE ASMAPS ',/,1X,78('&'))                     #GB
C 170 FORMAT(/' %% ERROR ASMAPS : STORAGE CODE ',I6,                    #GB
C    + ' VALUES ALLOWED IN DIRECT ACCESS 1 OR 0 '/)                     #GB
C
  100 FORMAT(1X,78('&')/' MODULE ASMAPS : ',20A4)                       #F
  110 FORMAT(' TABLEAU DE TAE A ASSEMBLER   (NOT) :',I6,/,              #F
     +       ' S.D.E. TAE      (NFTAE  ET NITAE ) : ',2I6,/,            #F
     +       ' S.D.E. NDL1     (NFNDL1 ET NINDL1) : ',2I6,/,            #F
     +       ' S.D.E. MUA      (NFMUAE ET NIMUAE) : ',2I6,/,            #F
     +       ' S.D.S. MUA      (NFMUAS ET NIMUAS) : ',2I6,/)            #F
  120 FORMAT(/' %% ERREUR ASMAPS : NFTAE DOIT ETRE POSITIF')            #F
  130 FORMAT(/' %% ERREUR ASMAPS : NOMBRE D''INDICES DU TABLEAU ',      #F
     +'ELEMENTAIRE SUR TAE ',I6,/,5X,' CODE DE STOCKAGE ',I6,/,         #F
     +5X,' CODE DE TRAITEMENT ',I6,/,                                   #F
     +20X,' CES VALEURS SONT INCOMPATIBLES'/)                           #F
  140 FORMAT(' ASSEMBLAGE DU TABLEAU ELEMENTAIRE ',I4,' A ',I4,         #F
     +' INDICE(S)',/,' DE CODE DE STOCKAGE ',I4,//,                     #F
     +               ' CODE DE STOCKAGE DE LA MATRICE GLOBALE ',I6/)    #F
  160 FORMAT(' NOMBRE DE MOTS EN MEMOIRE CENTRALE DE MUA ',I6,/)        #F
  150 FORMAT(' FIN DU MODULE ASMAPS ',/,1X,78('&'))                     #F
  170 FORMAT(/' %% ERREUR ASMAPS : LE CODE STOCKAGE ',I6,               #F
     + ' VALEURS PERMISES EN ACCES DIRECT 1 OU 0 '/)                    #F
C
      END
