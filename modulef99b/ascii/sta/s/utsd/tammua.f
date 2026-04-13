      SUBROUTINE TAMMUA(M,NFAMAT,NIAMAT,NFMUA,NIMUA)
C .....................................................................
C BUT :  TRANSFORMER UNE S.D. AMAT EN MEMOIRE CENTRALE EN UNE S.D MUA
C ---    EN ACCES DIRECT
C .....................................................................
C  PARAMETRES D'ENTREE :
C  -------------------
C  M      : SUPER TABLEAU DE TRAVAIL
C  NFAMAT : NUMERO DE FICHIER DE LA S.D.E. AMAT
C  NIAMAT : NUMERO DE NIVEAU DE LA S.D.E. AMAT
C  NTMUA  : NOMBRE DE TABLEAUX A ASSOCIER A LA SD MUA
C  PARAMETRES DE SORTIE :
C  ---------------------
C  NFMUA  : NUMERO DE FICHIER DE LA S.D.E. MUA
C  NIMUA  : NUMERO DE NIVEAU DE LA S.D.E. MUA
C .....................................................................
C PROGRAMMEUR  : MARINA VIDRASCU  INRIA  JANVIER 1987
C .....................................................................
      CHARACTER*4 CHAR4
      CHARACTER*80 KINFO
      DIMENSION M(*),NZMUA(19),NZAMAT(22)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      COMMON /ALAMAT/NEAMAT,NAMA0,IAAMA0,LAMA0,NAMA1,IAAMA1,LAMA1,
     +                      NAMA2,IAAMA2,LAMA2,NAMA3,IAAMA3,LAMA3,
     +                      NAMA4,IAAMA4,LAMA4,NAMA5,IAAMA5,LAMA5,
     +                      NAMA6,IAAMA6,LAMA6
      EQUIVALENCE (NEMUA,NZMUA(1)),(NEAMAT,NZAMAT(1))
  100 FORMAT(1X,78('&')/' MODULE TAMMUA : ',20A4/1X,78('&')/)
  110 FORMAT(' S.D.E. AMAT          (NFAMAT ET NIAMAT) : ',2I6,/,
     +       ' S.D.S. MUA           (NFMUA  ET NIMUA ) : ',2I6)
  120 FORMAT(/' %% ERREUR TAMMUA : LE FICHIER ',I6,' A DES PAGES DE',
     +       I6,' MOTS , UNE LIGNE DE LA MATRICE NECESSITE ',I6,
     +       ' MOTS'/' ** REMEDE : AUGMENTER LA TAILLE DES PAGES DU ',
     +       'FICHIER EN ACCES DIRECT ET RELANCER TAMMUA'/)
  130 FORMAT(/' %% ERREUR TAMMUA : LES',I6,' PAGES DU FICHIER NFMUA',
     +       I6,' SONT INSUFFISANTES '/' ** REMEDE : MAJORER CE NOMBRE',
     +       ' DE PAGES'/)
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KINFO('TITRE')
      IF ( IMPRE .GT. 2 ) WRITE(IMPRIM,110) NFAMAT,NIAMAT,NFMUA,NIMUA
C
C    ADRESSAGE DE LA S.D. AMAT
C    -------------------------
      CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,NZAMAT,22,NCAMAT,ICAMAT)
      IF (NFAMAT .GT. 0) READ(NFAMAT) LE,(M(IAAMA6+I-1),I = 1,LE)
      NTDL   = M(IAAMA2)
      NTY    = M(IAAMA2+1)
      NCODST = M(IAAMA2+5)
      ND     = M(IAAMA2+6)
      NOE    = M(IAAMA2+7)
C
C    ADRESSAGE DE LA S.D.S MUA
C    -------------------------
      CALL INICSD(M,'MUA ',NIMUA,NZMUA,19,NCMUA,ICMUA)
      CALL TYPMOT(NTY,NBREMO)
      LMUA0 = MAX(LMUA0,32)
      CALL READRE(1,CHAR4(NMUA0),IAMUA0,LMUA0,M,NRET)
C
C    INITIALISATION DU 1-ER TABLEAU DE LA S.D MUA
C    --------------------------------------------
      NTMUA = M (IAAMA0+31)
      CALL INTAB0('MUA ',NIMUA,NTMUA,M(IAMUA0))
      IF ( NTMUA .GT. 0 ) THEN
         LMUA1     = 22 * NTMUA
         CALL READRE(1,CHAR4(NMUA1),IAMUA1,LMUA1,M,NRET)
         CALL TRTATA(M(IAAMA1),M(IAMUA1),LMUA1)
      END IF
C
C    LE TABLEAU MUA2
C    ---------------
      LMUA2 = MAX(LMUA2,12)
      CALL READRE(1,CHAR4(NMUA2),IAMUA2,LMUA2,M,NRET)
      M(IAMUA2)      = NTY
      M(IAMUA2 + 1 ) = 1
      M(IAMUA2 + 2 ) = NTDL
      M(IAMUA2 + 4 ) = 1
      M(IAMUA2 + 5 ) = NCODST
      M(IAMUA2 + 8 ) = ND
      M(IAMUA2 + 9 ) = NOE
      M(IAMUA2 + 10) = NTDL
      M(IAMUA2 + 11) = 1
C
C    ADRESSAGE ET CALCUL DU TABLEAU MUA4,
C    MUA4(I+1) = ADRESSE DU DERNIER COEFFICIENT DIAGONAL DU DL I
C    --------------------------------------------------------------
      LMUA4  = MAX(LMUA4,NTDL+1)
      CALL READRE(1,CHAR4(NMUA4),IAMUA4,LMUA4,M,NRET)
      LBDPDL = 0
      M(IAMUA4) = 0
      DO 1 I = 1,NTDL
         LL     = I - M(IAAMA5 +M(IAAMA4+I-1))+1
         LBDPDL = MAX(LBDPDL,LL)
         M(IAMUA4+I) = M(IAMUA4+I-1) + LL
    1 CONTINUE
      IF (ND .NE. 0) THEN
         LBDP = (LBDPDL - 1)/ND + 1
      ELSE
         LBDP = LBDPDL
      END IF
      M(IAMUA2 + 6 ) = LBDP
      M(IAMUA2 + 7 ) = LBDPDL
C
C     FICHIER EN ACCES DIRECT
C     -----------------------
      NFMUAD = -NFMUA
      IPROT  = 0
      CALL OUVDIR(NFMUAD,NBPAGE,LPAGE,IPLEC,IPROT,M)
C
C     TABLEAU MUA3
C     ------------
      LMUA30 = MAX(LMUA3,NBPAGE)
      CALL READRE(1,CHAR4(NMUA3),IAMUA3,LMUA30,M,NRET)
C     DECOUPAGE EN PAGES DE TAILLE < LPAGE
      J     = 0
      NBLOC = 1
      NCOL  = 0
      M(IAMUA3) = 0
C
C     MATRICE NON DIAGONALE
C     ---------------------
      DO 2 I = 1,NTDL
         J1 = (M(IAMUA4+I)-M(IAMUA4-1+I)) * NBREMO
         IF ( J1 .GT. LPAGE ) THEN
             WRITE (IMPRIM,120) NFMUA,LPAGE,J1
             CALL ARRET(120)
         END IF
         IF ( J+J1 .LE. LPAGE ) GO TO 3
         M(IAMUA3+NBLOC) = I - 1
         J = 0
         NCOL  = MAX(NCOL,I-1-M(IAMUA3-1+NBLOC))
         NBLOC = NBLOC + 1
         IF ( NBLOC .GT. NBPAGE ) THEN
            WRITE (IMPRIM,130) NBPAGE,NFMUA
            CALL ARRET(130)
         END IF
    3    J = J + J1
    2 CONTINUE
      NCOL = MAX(NCOL,NTDL-M(IAMUA3-1+NBLOC))
C
      M(IAMUA3+NBLOC) = NTDL
      M(IAMUA2 + 1 )  = NBLOC
      M(IAMUA2 + 2 )  = NCOL
      M(IAMUA2 + 3 )  = LPAGE
      LMUA5 = LPAGE
C
C     MISE A JOUR DE LA TAILLE DE MUA3
C     --------------------------------
      LMUA3 = MAX(LMUA3,NBLOC+1)
      CALL READRE(1,CHAR4(NMUA3),IAMUA3,LMUA3,M,NRET)
      NEMUA = 0
C
C     ADRESSAGE DU TABLEAU MUA5
C     -------------------------
      CALL READRE(NTY,CHAR4(NMUA5),IAMUA5,LMUA5,M,NRET)
C
C     SAUVEGARDE DE LA S.D. MUA ( SANS LA MATRICE )
C     ---------------------------------------------
      CALL SDSAUV(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA,I)
C
C     CONSTRUCTION ET ECRITURE DE LA MATRICE
C
      CALL CMUA5D(NTDL,M(IAAMA4),LAMA5,M(IAAMA5),M(IAAMA6),NBLOC,
     +            M(IAMUA3),M(IAMUA4),LPAGE,NBREMO,M(IAMUA5),
     +            NFMUAD,NEMUA)
      END
