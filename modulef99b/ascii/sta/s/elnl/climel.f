      SUBROUTINE CLIMEL(M,NDIM,IEAXI,PENAL,VTG,NFTAE,NITAE,NFBDCL,
     +                  NIBDCL,NFAMA1,NIAMA1,MODE,NFMATR,NIMATR)
C ...................................................................
C    BUT : ASSEMBLAGE DE LA MATRICE DE PRECONDITIONNEMENT
C          ASSEMBLAGE DE LA MATRICE POUR LA CONSTRUCTION DU
C          SECOND MEMBRE DANS RESOLU
C          CREATION ET CALCUL DE JLOG
C    NB  : LES CONDITIONS AUX LIMITES IMPOSEE OU EN RELATION LINEAIRE
C          SONT PRISES EN COMPTE DANS LA MATRICE DE PRECONDITIONNEMENT
C --------------------------------------------------------------------
C    PARAMETRES :
C    -----------
C    ENTREES : NDIM  : DIMENSION DE L'ESPACE
C              IEAXI : 0 PAS D'AXISYMETRIQUE
C                      1 AXISYM SANS TORSION
C                      2 AVEC TORSION
C              BDCL  : (SORTIE CLASSIQUE DE COBDC2)
C              TAE   : (SORTIE DE TAE)
C              AMAT1 : (SORTIE DE PREPGC AVEC ND=1)
C              PENAL : (COEFFICIENT DE PENALISATION DU CONTACT)
C              VTG   : (DIAGONALE DE LA MATRICE DE PRECONDITIONNEMENT
C                      POUR UN DEGRE DE LIBERTE IMPOSE
C              MODE  : 1 MATRICE DE PRECONDITIONNEMENT DE TYPE MUA
C                      2 MATRICE AMAT
C    SORTIES : AMAT  : MATRICE POUR LA CONSTRUCTION DU SECOND MEMBRE
C                      DANS RESOLU
C              MATR  : MATRICE DE PRECONDITIONNEMENT AVEC JLOG EN
C                      TABLEAU ASSOCIE
C -------------------------------------------------------------------
C   PROGRAMMEUR : MARINA VIDRASCU (INRIA)
C -------------------------------------------------------------------
      CHARACTER*4 CHAR4
      DOUBLE PRECISION PENAL
      COMMON /ALBDCL/ NEBDCL,NBDC0,IABDC0,LBDC0,  NBDC1,IABDC1,LBDC1,
     +                NBDC2,IABDC2,LBDC2,  NBDC3,IABDC3,LBDC3,
     +                       NBCD4,IABDC4,LBDC4,  NBDC5,IABDC5,LBDC5,
     +                       NBDC6,IABDC6,LBDC6
      COMMON /ALAMAT/ NEAMAT,NAMA0,IAAMA0,LAMA0,  NAMA1,IAAMA1,LAMA1,
     +                       NAMA2,IAAMA2,LAMA2,  NAMA3,IAAMA3,LAMA3,
     +                       NAMA4,IAAMA4,LAMA4,  NAMA5,IAAMA5,LAMA5,
     +                       NAMA6,IAAMA6,LAMA6
      COMMON /ALMUA / NEMUA ,NMUA0,IAMUA0,LMUA0,  NMUA1,IAMUA1,LMUA1,
     +                       NMUA2,IAMUA2,LMUA2,  NMUA3,IAMUA3,LMUA3,
     +                       NMUA4,IAMUA4,LMUA4,  NMUA5,IAMUA5,LMUA5
      COMMON /ALTAE / NETAE ,NTAE0,IATAE0,LTAE0,  NTAE1,IATAE1,LTAE1,
     +                       NTAE2,IATAE2,LTAE2,  NTAE3,IATAE3,LTAE3,
     +                       NTAE4,IATAE4,LTAE4,  NTAE5,IATAE5,LTAE5,
     +                       NTAE6,IATAE6,LTAE6
      DIMENSION M(*),NZBDCL(22),NZTAE(22),NZAMAT(22),NZMUA(19)
      EQUIVALENCE (NETAE,NZTAE(1)) , (NEBDCL,NZBDCL(1)),
     +            (NEMUA,NZMUA(1)) , (NEAMAT,NZAMAT(1))
C
C
C              1)       ADRESSAGE ET RESTAURATION
C                       --------------------------
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +            NCBDCL,ICBDCL)
      NTY    = M(IABDC2)
      NCLRL  = M(IABDC2+2)
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,
     +            NCTAE,ICTAE)
      IF (IEAXI .NE. 0) THEN
         IATAE6 = 0
         LTAE6  = 2*LTAE6
         CALL READRE(NTY,CHAR4(NTAE6),IATAE6,LTAE6,M,N)
      END IF
      NE     = M(IATAE2)
      NOE    = M(IATAE2+1)
      NTDLB  = NOE*NDIM
      IF (IEAXI .EQ. 0) THEN
         NDINC  = NDIM
      ELSE IF (IEAXI .EQ. 1) THEN
         NDINC  = 2
      ELSE
         NDINC  = 3
      END IF
      NTDL   = NOE * NDINC
      NTACE  = M(IATAE2+2)
      CALL SDREST(M,'AMAT',NFAMA1,NIAMA1,NZAMAT,22,
     +            NCAMA1,ICAMA1)
      NTCOEF = M(IAAMA2+2)
      CALL TYPMOT(NTY,NBREMO)
      LAMA6  = NTCOEF*NBREMO
      IF (IEAXI .NE. 0) LAMA6 = 2 * LAMA6
      CALL READRE(NTY,CHAR4(NAMA6),IAAMA6,LAMA6,M,N)
      IA14   = IAAMA4
      IA15   = IAAMA5
      IA16   = IAAMA6
      M(IAAMA2+8) = 1
      IF (IEAXI .NE. 0) M(IAAMA2+8) = 2
      CALL SAUCSD(M,'AMAT',NIAMA1,NZAMAT,22,NCAMA1,ICAMA1)
      IF (MODE .EQ. 1) THEN
C        ---- MATR EST DE TYPE MUA
C        -------------------------
         CALL INICSD(M,'MUA ',NIMATR,NZMUA,19,NCMUA,ICMUA)
C        --- TABLEAU MUA0
         LMUA0 = 32
         CALL READRE(1,CHAR4(NMUA0),IAMUA0,LMUA0,M,N)
         CALL INTAB0('MUA ',NIMATR,0,M(IAMUA0))
C        --- TABLEAU MUA1
         LMUA1 = 22
         NOMAS = NMUA1
         M(IAMUA0+31) = 1
C        --- TABLEAU MUA2
         LMUA2 = 12
         CALL READRE(1,CHAR4(NMUA2),IAMUA2,LMUA2,M,N)
         M(IAMUA2)    = NTY
         M(IAMUA2+1)  = 1
         M(IAMUA2+2)  = NTDL
         M(IAMUA2+4)  = 1
         M(IAMUA2+5)  = 1
         M(IAMUA2+8)  = 1
         M(IAMUA2+9)  = NTDL
         M(IAMUA2+10) = NTDL
         M(IAMUA2+11) = 1
C        --- TABLEAU MUA3
         LMUA3        = 2
         CALL READRE(1,CHAR4(NMUA3),IAMUA3,LMUA3,M,N)
         M(IAMUA3)    = 0
         M(IAMUA3+1)  = NTDL
C        --- TABLEAU MUA4
         LMUA4        = NTDL + 1
         CALL READRE(1,CHAR4(NMUA4),IAMUA4,LMUA4,M,N)
         IAPOI1       = IAMUA4
      ELSE
C        --- MATRIACE AMAT
C        -----------------
         CALL COPISD(M,'AMAT',4,NIAMA1,NCAMA1,ICAMA1,NIMATR,NCAMAT,
     +               ICAMAT)
         CALL INICSD(M,'AMAT',NIMATR,NZAMAT,22,NCAMAT,ICAMAT)
C        --- TABLEAU AMA1
         LAMA1  = 22
         NOMAS  = NAMA1
         M(IAAMA0+31) = 1
C        --- ADRESSER LE TABLEAU AMAT4
         LAMA4  = NTDL+1
         CALL READRE(1,CHAR4(NAMA4),IAAMA4,LAMA4,M,N)
         IAPOI1 = IAAMA4
      END IF
C
C              2)       CONSTRUCTION DE JLOG
C                      ----------------------
C     LE TABLEAU JLOG EST ASSOCIE A LA MATRICE DE PRECONDITIONNEMENT
      IALOG   = 0
      LLOG    = NTDLB
      CALL READRE(1,'JLOG',IALOG,LLOG,M,N)
      DO 1 I = 1,LLOG
         M(IALOG+I-1) = 0
    1 CONTINUE
C
      LAS       = 22
      IAAS      = 0
      CALL READRE(1,CHAR4(NOMAS),IAAS,LAS,M,N)
      M(IAAS)   = ICHAR4('JLOG')
      M(IAAS+1) = IALOG
      M(IAAS+2) = NTDLB
      M(IAAS+3) = 1
      CALL TRCHTA ('LE TABLEAU JLOG CONTIENT LE POINTEUR SUR LES DEGRES
     + DE LIBERTES LIBRES (0) OU BLOQUES (1)',M(IAAS+4),18)
      NCART  = M(IABDC2+1)
C     --- NUMERO DU NOEUD      BDC3(2,I)
C     --- NUMERO DE L'INCONNUE BDC3(3,I)
      IAT = IABDC3+1
      DO 2 I = 1,NCART
         NONEU = M(IAT)
         NINC  = M(IAT+1)
C        ---   JLOG(NONEU,NINC) = 1
         M(IALOG+(NINC-1)*NOE+NONEU-1) = 1
         IAT   = IAT+3
    2 CONTINUE
C              3)      CONSTRUCTION DE NDL ET NVOI
C                      ----------------------------
C     NDL(I+1)-NDL(I) = NOMBRE DE DL LIE A I PAR CONTACT(I EXCLU)
C     NVOI(J) = NUMERO DU J-NDL(I) DL LIE A I PAR CONTACT(I EXCLU)
C     CES DL SONT RANGES PAR ORDRE CROISSANT
      IF (NCLRL .NE. 0) THEN
         CALL MAXTAM(M,IAVOI,L)
         CALL READRE(1,'NVOI',IAVOI,L,M,N)
         CALL CONVOI(NOE,NDINC,NCLRL,M(IABDC5),M(IAPOI1),M(IAVOI),LVOI)
         IF (LVOI .NE. 0) THEN
            CALL READRE(1,'NVOI',IAVOI,LVOI,M,N)
         ELSE
            CALL TUER('NVOI',M)
            IAVOI = 1
         END IF
      ELSE
         DO 3 I = 1,NTDL+1
              M(IAPOI1+I-1) = 0
    3    CONTINUE
         LVOI = 0
      END IF
C
C             4)       CONSTRUCTION DE AMAT4 ET AMAT5 OU MUA4
C                      --------------------------------------
      IF (MODE .EQ. 2) THEN
         IAAMA1 = IAAS
C        ADRESSER LES TABLEAUX AMAT5,AMAT6
         LAMA5 = NTCOEF * NDINC + LVOI
         CALL READRE(1,CHAR4(NAMA5),IAAMA5,LAMA5,M,N)
         LAMA6 = LAMA5*NBREMO
         CALL READRE(NTY,CHAR4(NAMA6),IAAMA6,LAMA6,M,N)
         IAMATR = IAAMA6
         IAPOI2 = IAAMA5
         M(IAAMA2)   = NTDL
         M(IAAMA2+2) = LAMA5
         M(IAAMA2+3) = LAMA5+LAMA6
         M(IAAMA2+7) = NTDL
         M(IAAMA3+1) = M(IAAMA2)
      END IF
      CALL COMAT4(NOE,NDINC,M(IAVOI),M(IA14),M(IA15),M(IALOG),
     +            M(IAPOI1),M(IAPOI2),LBDP,MODE)
C
      IF (MODE .EQ. 1) THEN
         IAMUA1 = IAAS
         LMUA5  = M(IAMUA4+NTDL)*NBREMO
         CALL READRE(NTY,CHAR4(NMUA5),IAMUA5,LMUA5,M,N)
         IAMATR = IAMUA5
         IAPOI2 = IAPOI1
         M(IAMUA2+3) = LMUA5
         M(IAMUA2+6) = LBDP
         M(IAMUA2+7) = LBDP
      END IF
C             5)       ASSEMBLAGE DE AMAT16 ET DE AMAT6 OU MUA5
C                      ----------------------------------------
      NOT = 1
      LTAB = M(IATAE4)/NBREMO
      CALL COMAT6(NE,NOE,NDINC,NCLRL,IEAXI,M(IALOG),M(IA14),M(IA15),
     +            M(IAPOI1),M(IAPOI2),NFTAE,M(IATAE5),NTACE,NOT,LTAB,
     +            M(IATAE6+2),M(IATAE6+1),M(IABDC5),M(IABDC6),PENAL,
     +            VTG,M(IA16),M(IAMATR),MODE)
C
C            6)        SAUVEGARDE DE AMAT (OU MUA) ET AMAT1
C                      ------------------------------------
      IF (MODE .EQ. 1) THEN
         CALL SDSAUV(M,'MUA ',NFMATR,NIMUA,NZMUA,22,NCMUA,ICMUA,
     +                     IOPT)
         IF (NFMATR.GT.0) WRITE(NFMATR) LMUA5,(M(IAMUA5+I-1),I=1,LMUA5)
      ELSE
         CALL SDSAUV(M,'AMAT',NFMATR,NIMATR,NZAMAT,22,NCAMAT,ICAMAT,
     +                         IOPT)
         IF (NFMATR.GT.0) WRITE(NFMATR) LAMA6,(M(IAAMA6+I-1),I=1,LAMA6)
         CALL INICSD(M,'AMAT',NIAMA1,NZAMAT,22,NCAMA1,ICAMA1)
      END IF
C
      CALL SDSAUV(M,'AMAT',NFAMA1,NIAMA1,NZAMAT,22,NCAMA1,ICAMA1,
     +                      IOPT)
      LE = LAMA6
      IF (IEAXI .NE. 0) LE = LE/2
      IF (NFAMA1 .GT. 0) THEN
         WRITE(NFAMA1) LE,(M(IAAMA6+I-1),I=1,LE)
         IF(IEAXI .NE. 0) WRITE(NFAMA1) LE,(M(IAAMA6+I-1),I=LE+1,LAMA6)
      END IF
      END
