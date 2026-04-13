      SUBROUTINE ASSMUA(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFMUAS,NIMUAS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ASSEMBLAGE DE LA MATRICE PROFIL A PARTIR DE LA  S.D.E TAE
C  ---   PAR PAQUETS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  ---------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  NOT    : NUMERO DU TABLEAU A ASSEMBLER,ASSOCIE A CHAQUE ELEMENT
C  NF(NI)TAE  : FICHIER ET NIVEAU DE LA S.D.E TAE  ICI TOUJOURS > 0
C  NF(NI)MUA  : FICHIER ET NIVEAU DE LA S.D.E MUA
C  NF(NI)MUAS : FICHIER ET NIVEAU DE LA S.D.S MUA
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU   INRIA 1989
C  ...................................................................
      CHARACTER*4 CHAR4 ,NOMCOU,NUMALP*1,KINFO*80,TITRE0*80
      DIMENSION M(*),NZMUA(19),NZTAE(22),IN(4,4)
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      TITRE0 = KINFO('TITRE')
C
C     IMPRESSIONS ET RECUPERATION DE LA S.D.E TAE
C     -------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) TITRE0
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NOT,NFTAE,NITAE,
     +               NFNDL1,NINDL1,NFMUA,NIMUA,NFMUAS,NIMUAS
C
      IF ( NFTAE .LE. 0 ) THEN
         WRITE (IMPRIM,120)
         CALL ARRET(120) 
      END IF
C
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE)
      IATAE0 = M(ICTAE+2)
      IATAE1 = M(ICTAE+5)
      IATAE2 = M(ICTAE+8)
      IATAE3 = M(ICTAE+11)
      IATAE4 = M(ICTAE+14)
      IATAE5 = M(ICTAE+17)
      IATAE6 = M(ICTAE+20)
C
      NTTAE  = M(IATAE0+31)
      NIV    = M(IATAE0+29)
      NE     = M(IATAE2)
      NOE1   = M(IATAE2+1)+1
      NTACE  = M(IATAE2+2)
      IF (M(IATAE2+9) .LT. 0) THEN
         LVECT = -M(IATAE2+9)
         KI    = 2
      ELSE
         LVECT = 1
         KI    = 1
      END IF
      NNOMAX = M(IATAE2+3)/LVECT
      ND     = M(IATAE2+4)
      NDLMAX = M(IATAE2+5)
      NDLEL  = NDLMAX*NNOMAX
C
C     ADRESSAGE DE LA S.D.E NDL1
C     --------------------------
      NTDL=LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     ADRESSAGE DE LA S.D.E MUA .
C     -------------------------
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      IAMUA2 = M(ICMUA+8)
      NCODSA = M(IAMUA2+5)
C
C     COMPATIBILITE DES DONNEES
C     -------------------------
      I     = 4*(NOT-1)
C      NMNST = M(IATAE4+I)      OPTIM
      NTYT  = M(IATAE4+I+1)
      NINDI = M(IATAE4+I+2)
      NCODE = M(IATAE4+I+3)
      CALL TYPMOT(NTYT,NBREMO)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,140) NOT,NINDI,NCODE,NCODSA
C
C     LA MATRICE INITIALEMENT DIAGONALE A L ASSEMBLAGE SUBIT ENSUITE
C     DES C.L. EN RELATION LINEAIRE LA RENDANT NON DIAGONALE
C     --------------------------------------------------------------
      IF ( NCODSA.EQ. 1.AND. NCODE.EQ.0)   NCODSA = 4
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
      IAMUA0 = M(ICMUAS+2)
      IAMUA2 = M(ICMUAS+8)
      IAMUA4 = M(ICMUAS+14)
      LMUA5        = M(IAMUA2+3)
      M(ICMUAS+18) = LMUA5
      CALL READRE(NTYT,CHAR4(M(ICMUAS+16)),M(ICMUAS+17),LMUA5,M,LE)
      IAMUA5       = M(ICMUAS+17)
      M(IAMUA2)    = NTYT
      M(IAMUA2+11) = 1
      M(IAMUA0+30) = 1
C
C     INITIALISER LA MATRICE
C     ----------------------
      IF (NTYT.EQ.2) THEN
        CALL AZEROR(LMUA5,1,1,M(IAMUA5))
      ELSE IF (NTYT.EQ.5) THEN
        CALL AZEROD(LMUA5/NBREMO,1,1,M(IAMUA5))
      ELSE
        WRITE(IMPRIM,1000)
        CALL ARRET(1000) 
      ENDIF
C
C     VERIFIER SI LE MAILLAGE A ETE COLORIE
C     -------------------------------------
C
C     NCOUL = 0 : LE TABLEAU DES COULEURS N'EXISTE PAS DANS TAE
C                 LES PAQUETS SONT TOUS DE LONGUEUR LVECT , SAUF
C                 PEUT-ETRE LE DERNIER
C     NCOUL = 1 : LE MAILLAGE EST COLORIE ; RECHERCHE DANS TAE
C                 DE COU,TABLEAU DES COULEURS
C
      NCOUL  = 0
      IF (IATAE1 .NE. 0) THEN
         NOMCOU = 'TA'//NUMALP(NIV)//'7'
         DO 1 I = 0,NTTAE-1
            IF (M(IATAE1+I*22).EQ.ICHAR4(NOMCOU)) THEN
               IACOU  = M(IATAE1+I*22+1)
               LCOU   = M(IATAE1+I*22+2)
               NC     = LCOU-1
               NCOUL  = 1
            END IF
 1       CONTINUE
      END IF
      IF (NCOUL .EQ. 0) THEN
         NC    = NE/LVECT
         NREST = MOD(NE,LVECT)
         IF (NREST.NE.0) NC = NC+1
      END IF
C
C
C     LECTURE DES TYPES D'ELTS ET REORGANISATION DES NBRES 
C     DE DL / NOEUDS / TYPE
C
      NTYELM = M(IATAE2 + 6)
      CALL READRE(1,':NDT',IANDT,NTYELM*NNOMAX,M,NRET)
      III = 0
      IANDLY = IATAE3 + NTYELM
      DO 7 II=1,NTYELM
         NNOETY = M(IATAE3+II-1)
         DO 3 IJ=1,NNOETY
            III = III + 1
            M(IANDT+(II-1)*NNOMAX+IJ-1) = M(IANDLY+III-1)
 3       CONTINUE
         DO 5 IJ=NNOETY+1,NNOMAX
            M(IANDT+(II-1)*NNOMAX+IJ-1) = 0
 5       CONTINUE 
 7    CONTINUE
C
C     TABLEAUX DE TRAVAIL
C     -------------------
      CALL READRE(1,':NDL',IANDLI,NNOMAX+1,M,NRET)
      CALL READRE(1,':L',IAL,NNOMAX,M,NRET)
      CALL READRE(1,':NOD',IANODL,LVECT*NDLEL,M,NRET)
      CALL READRE(1,':ADR',IALIG,LVECT*3,M,NRET)
      IACOL  = IALIG + LVECT
      IACOEF = IACOL + LVECT
C
C  ======================================
C  === BOUCLE SUR LES ENREGISTREMENTS ===
C  ======================================
C
      DO 10 II=1,NC
C
C        LECTURE DES NOEUDS.
C        --------------------
C        CALCUL DE NDLEL:NOMBRE DE DEGRES DE LIBERTE DE CHAQUE
C        ELEMENT DU BLOC
C
         READ (NFTAE)LE,NTYE,NNO,(M(IATAE5+I-1),I=1,LE-2)
C
C        SAUT DES TABLEAUX INUTILES
C        ----------------------------
         DO 2 I=1,NOT-1
               READ(NFTAE)
  2      CONTINUE
C
C        LECTURE DES MATRICES ELEMENTAIRES TAE6
C        --------------------------------------
         NINDI1 = M(IATAE4+4*NOT-2)
         READ(NFTAE) LE1,(IN(NOT,I),I=1,NINDI1),
     &               (M(IATAE6+I-1),I=1,LE1-NINDI1)
C
         IF (NCOUL .EQ. 0) THEN
            LSUP = LVECT
            IF (II .EQ. NC .AND. NREST .NE. 0) LSUP = MIN(NREST,LVECT)
         ELSE
             LSUP = M(IACOU+II)- M(IACOU+II-1)
         END IF
C
C        APPEL DE L'ALGORITHME
C        -----------------------
         IF (ND .EQ. 1) THEN
            IADELI = IATAE5
            NDLEL  = NNO
         ELSE
C
C           TOUS LES ELEMENTS D'UN PAQUET ONT LES MEMES CARACTERISTIQUES
C
            IANDTX = IANDT + (NTYE-1)*NNOMAX
            NDLEL  = 0
            DO 13 I=1,NNO
C               NDLEL = NDLEL+NDL(M(IATAE5+I-1)+1)-NDL(M(IATAE5+I-1))
               NDLEL = NDLEL + M(IANDTX+I-1)
 13         CONTINUE
            CALL NOEUDS(LSUP,IN(NOT,2),NNO,NDLEL,M(IATAE5),M(IAL),
     &                 M(IANDLI),M(IANODL),NNOMAX,M(IANDTX))
            IADELI = IANODL
         END IF
         IF (NCODE .GT. 0) THEN
C
C        --------------------------
C        --- MATRICE SYMETRIQUE ---
C        --------------------------
C
         IF (NTYT .EQ. 2) THEN
            CALL ASSYMR(M(IADELI),NDLEL,LVECT,LSUP,M(IATAE6),IN(NOT,KI),
     +                  M(IAMUA5),LMUA5,M(IAMUA4),NTDL,
     +                  M(IALIG),M(IACOL),M(IACOEF))
         ELSE IF (NTYT.EQ.5) THEN
            CALL ASSYMD(M(IADELI),NDLEL,LVECT,LSUP,M(IATAE6),IN(NOT,KI),
     +                  M(IAMUA5),LMUA5/NBREMO,M(IAMUA4),NTDL,
     +                  M(IALIG),M(IACOL),M(IACOEF))
         END IF
C
         ELSE IF (NCODE .LT. 0) THEN
C
C        ------------------------------
C        --- MATRICE NON SYMETRIQUE ---
C        ------------------------------
C
         IF (NTYT .EQ. 2) THEN
            CALL ASNSYR(M(IADELI),NDLEL,LVECT,LSUP,M(IATAE6),IN(NOT,KI),
     +                  IN(NOT,KI+1),M(IAMUA5),LMUA5,M(IAMUA4),NTDL,
     +                  M(IALIG),M(IACOL),M(IACOEF))
         ELSE IF (NTYT.EQ.5) THEN
            CALL ASNSYD(M(IADELI),NDLEL,LVECT,LSUP,M(IATAE6),IN(NOT,KI),
     +                  IN(NOT,KI+1),M(IAMUA5),LMUA5/NBREMO,M(IAMUA4),
     +                  NTDL,M(IALIG),M(IACOL),M(IACOEF))
         END IF
C
         ELSE IF (NCODE .EQ. 0) THEN
C
C        -------------------------
C        --- MATRICE DIAGONALE ---
C        -------------------------
C
         IF (NTYT .EQ. 2) THEN
            CALL ASDIAR(M(IADELI),NDLEL,LVECT,LSUP,M(IATAE6),IN(NOT,KI),
     +                  M(IAMUA5),LMUA5,M(IAMUA4),NTDL,NCODSA)
         ELSE IF (NTYT.EQ.5) THEN
            CALL ASDIAD(M(IADELI),NDLEL,LVECT,LSUP,M(IATAE6),IN(NOT,KI),
     +                  M(IAMUA5),LMUA5/NBREMO,M(IAMUA4),NTDL,NCODSA)
         END IF
C
         END IF
         DO 4 I=NOT+1,NTACE
            READ(NFTAE)
   4     CONTINUE
   10 CONTINUE
C
C     SAUVEGARDE DE LA S.D.S. MUA
C     ---------------------------
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,M(ICMUAS),19,NCMUAS,ICMUAS,
     +              I)
      IF ( NFMUAS .GT. 0 ) THEN
         I = NTDL+1
         IF(NCODSA.EQ.0) I = 2
         LE = M(IAMUA4+I-1)*NBREMO
         WRITE(NFMUAS) LE,(M(IAMUA5-1+I),I = 1,LE)
      END IF
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE ASSMUA : ',20A4)                       #GB
C 110 FORMAT(' ARRAY OF TAE TO ASSEMBLE         (NOT) :',I6,/,          #GB
C    +       ' INPUT D.S. TAE       (NFTAE AND NITAE) : ',2I6,/,        #GB
C    +       ' INPUT D.S. NDL1    (NFNDL1 AND NINDL1) : ',2I6,/,        #GB
C    +       ' INPUT D.S. MUA     (NFMUAE AND NIMUAE) : ',2I6,/,        #GB
C    +       ' OUTPUT D.S. MUA    (NFMUAS AND NIMUAS) : ',2I6,/)        #GB
C 120 FORMAT(' %% ERROR ASSMUA : NFTAE MUST BE POSITIVE')               #GB
C 140 FORMAT(' ASSEMBLY OF ELEMENT ARRAY ',I4,' HAS ',I4,               #GB
C    +' INDEX(CES), WITH STORAGE CODE ',I4,//,                          #GB
C    +' STORAGE CODE OF THE GLOBAL MATRIX ',I6/)                        #GB
C 150 FORMAT(' END OF MODULE ASSMUA ',/,1X,78('&'))                     #GB
C
C1000 FORMAT(1X,' %% ERROR ASSMUA : TYPE NOT IMPLEMENTED')              #GB
  100 FORMAT(1X,78('&')/' MODULE ASSMUA : ',20A4)                       #F
  110 FORMAT(' TABLEAU DE TAE A ASSEMBLER   (NOT) :',I6,/,              #F
     +       ' S.D.E. TAE      (NFTAE  ET NITAE ) : ',2I6,/,            #F
     +       ' S.D.E. NDL1     (NFNDL1 ET NINDL1) : ',2I6,/,            #F
     +       ' S.D.E. MUA      (NFMUAE ET NIMUAE) : ',2I6,/,            #F
     +       ' S.D.S. MUA      (NFMUAS ET NIMUAS) : ',2I6,/)            #F
  120 FORMAT(' %% ERREUR ASSMUA : NFTAE DOIT ETRE POSITIF')             #F
  140 FORMAT(' ASSEMBLAGE DU TABLEAU ELEMENTAIRE ',I4,' A ',I4,         #F
     +' INDICE(S),DE CODE DE STOCKAGE ',I4,//,                          #F
     +' CODE DE STOCKAGE DE LA MATRICE GLOBALE ',I6/)                   #F
  150 FORMAT(' FIN DU MODULE ASSMUA ',/,1X,78('&'))                     #F
 1000 FORMAT(1X,'ERREUR ASSMUA : TYPE NON IMPLEMENTE')                  #F
C
      END
