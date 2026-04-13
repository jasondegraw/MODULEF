      SUBROUTINE ASMAPC(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFMUAS,NIMUAS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ASSEMBLAGE DE LA MATRICE GLOBALE A PARTIR DES NE TABLEAUX NOT
C  ---  DE LA S.D.E TAE
C       VERSION TOUS LES TABLEAUX EN MEMOIRE CENTRALE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  ---------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  NOT    : NUMERO DU TABLEAU A ASSEMBLER,ASSOCIE A CHAQUE ELEMENT
C  NF(NI)TAE  : FICHIER ET NIVEAU DE LA S.D.E TAE  ICI TOUJOURS > 0
C  NF(NI)MUA  : FICHIER ET NIVEAU DE LA S.D.E MUA
C  NF(NI)MUAS : FICHIER ET NIVEAU DE LA S.D.S MUA
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN 189 ET IRIA PARIS NOVEMBRE  1979
C  ...................................................................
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
      EQUIVALENCE (NEMUA,NZMUA(1)) , (NETAE,NZTAE(1)), (X,I)
C
C     IMPRESSIONS ET RECUPERATION DE LA S.D.E TAE
C     -------------------------------------------
      WRITE (IMPRIM,99)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NOT,NFTAE,NITAE,
     +               NFNDL1,NINDL1,NFMUA,NIMUA,NFMUAS,NIMUAS
C
      IF ( NFTAE .LE. 0 ) THEN
         WRITE (IMPRIM,120)
         STOP
      END IF
C
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,I,LE)
      NE     = M(IATAE2)
      NOE1   = M(IATAE2+1)+1
      NTACE  = M(IATAE2+2)
      NNOMAX = M(IATAE2+3)
      ND     = M(IATAE2+4)
      NDLMAX = M(IATAE2+5)
C
C     ADRESSAGE DE LA S.D.E NDL1
C     --------------------------
      NTDL=LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     ADRESSAGE DE LA S.D.E MUA .
C     -------------------------
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      NCODSA = M(IAMUA2+5)
C
C     COMPATIBILITE DES DONNEES
C     -------------------------
      I     = 4*(NOT-1)
      NMNST = M(IATAE4+I)
      NTYT  = M(IATAE4+I+1)
      NINDI = M(IATAE4+I+2)
      NCODE = M(IATAE4+I+3)
      CALL TYPMOT(NTYT,NBREMO)
      X   = FLOAT(NMNST/NBREMO)+0.2
      LOA = SQRT(X)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,140) NOT,NINDI,NCODE,NCODSA
      IF(NINDI.EQ.1 .AND. NCODSA.GT.0 .AND. NCODE.GT.0) GOTO 23
      IF(NINDI.EQ.1 .AND. NCODSA.EQ.0 .AND. NCODE.EQ.0) GOTO 23
      IF(NINDI.EQ.2 .AND. NCODSA.EQ.-1.AND. NCODE.LT.0) GOTO 23
      IF(NINDI.EQ.1 .AND. NCODSA.EQ. 1.AND. NCODE.EQ.0) GOTO 24
      WRITE (IMPRIM,130) NINDI,NCODE,NCODSA
      STOP
C
C     LA MATRICE INITIALEMENT DIAGONALE A L ASSEMBLAGE SUBIT ENSUITE
C     DES C.L. EN RELATION LINEAIRE LA RENDANT NON DIAGONALE
C     --------------------------------------------------------------
   24 NCODSA = 4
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
      LA = MAX(M(IAMUA2+3),LA)
      CALL READRE(NTYT,CHAR4(NA),IAA,LA,M,LE)
      M(IAMUA2)    = NTYT
      M(IAMUA2+11) = 1
      M(IAMUA0+30) = 1
      IF ( ND .EQ. 1 ) THEN
C
C        1 DEGRE DE LIBERTE PAR NOEUDS
C        -----------------------------
         IF ( NBREMO .EQ. 1 )  THEN
            CALL ACCA1R(M(IAMU),M(IATAE5),M(IATAE6),M(IATAE6),LOA,
     +           NFTAE,NOT,NETAE,NE,NOE1,NTDL,NCODSA,NTACE,M(IAA))
         ELSE IF ( NBREMO .EQ. 2 ) THEN
C
C        MATRICE SYMETRIQUE ALIGNEMENT DES VARIABLES DOUBLE PRECISION
C
             IF ( NCODSA .GE. 0 ) THEN
                CALL ACCA1D(M(IAMU),M(IATAE5),M(IATAE6+1),M(IATAE6+2),
     +                      M(IATAE6+2),LOA,NFTAE,NOT,NETAE,NE,NOE1,
     +                      NTDL,NCODSA,NTACE,M(IAA))
                                  ELSE
C
C        MATRICE NON SYMETRIQUE
C
                CALL ACCA1D(M(IAMU),M(IATAE5),M(IATAE6),M(IATAE6+2),
     +                      M(IATAE6+2),LOA,NFTAE,NOT,NETAE,NE,NOE1,
     +                      NTDL,NCODSA,NTACE,M(IAA))
              END IF
           END IF
                               ELSE
C
C        PLUSIEURS DEGRES DE LIBERTE PAR NOEUD
C        -------------------------------------
C     MUU TABLEAU DES ADRESSES DES COEFFICIENTS DIAGONAUX DES D.L
C     D UN NOEUD
         IAMUU = 0
         CALL READRE(1,':MUU',IAMUU,NDLMAX*(NNOMAX+1),M,LE)
         IANODL = IAMUU + NDLMAX
C
         IF ( NBREMO .EQ. 1) THEN
            CALL ACCA2R(M,M(IAMU),M(IATAE5),M(IANODL),M(IAMUU),M(IATAE6)
     +       ,M(IATAE6),LOA,NFTAE,NOT,NETAE,NE,NTDL,NCODSA,NTACE,M(IAA))
         ELSE IF ( NBREMO .EQ. 2 ) THEN
C
           IF ( NCODSA .GE.0 ) THEN
C
C        MATRICE SYMETRIQUE ALIGNEMENT DES VARIABLES DOUBLE PRECISION
C
               CALL ACCA2D(M,M(IAMU),M(IATAE5),M(IANODL),M(IAMUU),
     +                     M(IATAE6+1),M(IATAE6+2),M(IATAE6+2),LOA,
     +                     NFTAE,NOT,NETAE,NE,NTDL,NCODSA,NTACE,M(IAA))
                               ELSE
C
C        MATRICE NON SYMETRIQUE
C
               CALL ACCA2D(M,M(IAMU),M(IATAE5),M(IANODL),M(IAMUU),
     +                     M(IATAE6),M(IATAE6+2),M(IATAE6+2),LOA,NFTAE,
     +                     NOT,NETAE,NE,NTDL,NCODSA,NTACE,M(IAA))
           END IF
           CALL TUER(':MUU',M)
         END IF
      END IF
C
C     SAUVEGARDE DE LA S.D.S. MUA
C     ---------------------------
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,NZMUA,19,NCMUAS,ICMUAS,
     +              I)
      IF ( NFMUAS .GT. 0 ) THEN
         I = NTDL+1
         IF(NCODSA.EQ.0) I = 2
         LE = M(IAMU+I-1)*NBREMO
         WRITE(NFMUAS) LE,(M(IAA-1+I),I = 1,LE)
         NEMUA = NEMUA+1
      END IF
C
      IF ( IABS(IMPRE) .GT. 3 ) THEN
         I = LMUA0 + LMUA1 + LMUA2 + LMUA3 + LMU + LA
         WRITE (IMPRIM,160) I
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C  99 FORMAT(1X,' THE NEW VERSION OF THIS PROGRAM IS ASSMUA',           #GB
C    +       ' IT HAS THE SAME ARGUMENTS')                              #GB
C 100 FORMAT(1X,78('&')/' MODULE ASMAPC : ',20A4)                       #GB
C 110 FORMAT(' ELEMENT ARRAY TO ASSEMBLE         (NOT) :',I6,/,         #GB
C    +       ' INPUT D.S. TAE       (NFTAE AND NITAE ) : ',2I6,/,       #GB
C    +       ' INPUT D.S. NDL1     (NFNDL1 AND NINDL1) : ',2I6,/,       #GB
C    +       ' INPUT D.S. MUA      (NFMUAE AND NIMUAE) : ',2I6,/,       #GB
C    +       ' OUTPUT D.S. MUA     (NFMUAS AND NIMUAS) : ',2I6,/)       #GB
C 120 FORMAT(/' %% ERROR ASMAPC : NFTAE MUST BE POSITIVE')              #GB
C 130 FORMAT(/' %% ERROR ASMAPC : NUMBER OF INDICES OF THE ',           #GB
C    +'ELEMENT ARRAY IN TAE ',I6,/,5X,'STORAGE CODE ',I6,/,             #GB
C    +5X,' PROCESSING CODE ',I6,/,                                      #GB
C    +20X,' THESE VALUES ARE INCOMPATIBLE'/)                            #GB
C 140 FORMAT(' ASSEMBLY OF THE ELEMENT ARRAY ',I4,' HAS ',I4,           #GB
C    +' INDEX(CES), OF STORAGE CODE ',I4,//,                            #GB
C    +' STORAGE CODE OF THE GLOBAL MATRIX ',I6/)                        #GB
C 160 FORMAT(' NUMBER OF WORDS IN CENTRAL MEMORY OF MUA ',I6,/)         #GB
C 150 FORMAT(' END OF MODULE ASMAPC ',/,1X,78('&'))                     #GB
C
   99 FORMAT(' LA NOUVELLE VERSION DE CE PROGRAMME EST ASSMUA',         #F
     +       ' AVEC LES MEMES PARAMETRES')                              #F
  100 FORMAT(1X,78('&')/' MODULE ASMAPC : ',20A4)                       #F
  110 FORMAT(' TABLEAU DE TAE A ASSEMBLER   (NOT) :',I6,/,              #F
     +       ' S.D.E. TAE      (NFTAE  ET NITAE ) : ',2I6,/,            #F
     +       ' S.D.E. NDL1     (NFNDL1 ET NINDL1) : ',2I6,/,            #F
     +       ' S.D.E. MUA      (NFMUAE ET NIMUAE) : ',2I6,/,            #F
     +       ' S.D.S. MUA      (NFMUAS ET NIMUAS) : ',2I6,/)            #F
  120 FORMAT(/' %% ERREUR ASMAPC : NFTAE DOIT ETRE POSITIF')            #F
  130 FORMAT(/' %% ERREUR ASMAPC : NOMBRE D''INDICES DU TABLEAU ',      #F
     +'ELEMENTAIRE SUR TAE ',I6,/,5X,' CODE DE STOCKAGE ',I6,/,         #F
     +5X,' CODE DE TRAITEMENT ',I6,/,                                   #F
     +20X,' CES VALEURS SONT INCOMPATIBLES'/)                           #F
  140 FORMAT(' ASSEMBLAGE DU TABLEAU ELEMENTAIRE ',I4,' A ',I4,         #F
     +' INDICE(S),DE CODE DE STOCKAGE ',I4,//,                          #F
     +' CODE DE STOCKAGE DE LA MATRICE GLOBALE ',I6/)                   #F
  160 FORMAT(' NOMBRE DE MOTS EN MEMOIRE CENTRALE DE MUA ',I6,/)        #F
  150 FORMAT(' FIN DU MODULE ASMAPC ',/,1X,78('&'))                     #F
C
      END
