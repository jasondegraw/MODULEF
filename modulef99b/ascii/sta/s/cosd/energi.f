      SUBROUTINE ENERGI (M,XM,DM,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFB,NIB,
     +   NFTAE,NITAE,NSM,FONINT,SOLEX,DSOLEX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCULER L'ERREUR EN NORME DE L'ENERGIE
C    ---    |A ( U-UH ; U-UH )|
C ..................................................................
C    PARAMETRES  :
C    ----------
C     M,XM,DM    : TABLEAU DE TRAVAIL
C     NF(NI)SD   : S.D. MAIL , COOR , B ( LA SOLUTION CALCULEE )
C     LA SOLUTION EXACTE EST CONNUE ET DONNEE PAR LA FONCTION:
C     SOLEX(J,X,Y,Z)  : J  NUMERO DU D.L.  X,Y,Z  COORDONNEES
C     DSOLEX(J,X,Y,Z) : IDEM SI PROBLEME EN DOUBLE PRECISION
C     NF(NI)TAE  : ETIQUETTE DE LA S.D TAE EN ENTREE OU SONT STOKEES
C                  LES RIGIDITES ELEMENTAIRES
C     NSM        : NUMERO DU CAS DE CHARGE A TRAITER
C ..................................................................
C    PROGRAMMEUR : BEN HAMIDA INRIA JANVIER 1989
C  .................................................................
      DOUBLE PRECISION ENERGD,ENERUD,DU,DSOLEX,DM(*)
      CHARACTER*80 NOMFIC
      DIMENSION M(*),XM(*),NZMUA(19)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NX(8),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,NM0A1(15),NMAI5,IAMAI5,LMAI5,NM3AB(48)
      COMMON/ALCOOR/NZCOOR(14),IACOO4,LCOO4
      COMMON/ALB/NZB(16)
      COMMON/ALMUA/NEMUA, NMUA0,IAMUA0,LMUA0 , NMUA1,IAMUA1,LMUA1,
     +                    NMUA2,IAMUA2,LMUA2 , NMUA3,IAMUA3,LMUA3,
     +                    NMUA4,IAMUA4,LMUA4 , NMUA5,IAMUA5,LMUA5
      COMMON/ALTAE/NZTAE(22)
      COMMON/ALTYNO/IFIL1(8),IATYN2,IFIL2(5),IATYN4,IFIL3(8),
     +              IATYN7,LTYN7
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      LOGICAL FONINT
      EXTERNAL SOLEX,DSOLEX
      EQUIVALENCE (NEMUA,NZMUA(1))
  900 FORMAT(1X,78('&')/' MODULE  ENERGI : ',20A4/1X,78('&'))
  910 FORMAT(3(/),5X,5('-'),' ERREUR ABSOLUE EN NORME ENERGIE =',E15.9,
     +       /,5X,5('-'),' NORME ENERGIE DE LA SOLUTION =',E15.9,
     +       /,5X,5('-'),' ERREUR RELATIVE EN NORME ENERGIE =',E15.9)
  920 FORMAT(3(/),78('&')/' FIN DU MODULE  ENERGI '/,78('&'))
C
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,900) NTITRE
      NFCOOS = 0
      NICOOS = NICOOR+1
      NTCOOS = 0
      IMPRES = IMPRE
      IMPRE  = 0
      CALL CORNOE(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFCOOS,NICOOS,NTCOOS)
      NFMAI = 0
C
      NFTYNO = 0
      NITYNO = 1
      NTATYN = 0
      CALL COTYNO(M,NFMAI,NIMAIL,NFTYNO,NITYNO,NTATYN)
      IMPRE  = IMPRES
C
C    RESTAURATION DE B
C    -----------------
      CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB,IACB)
      IAB4  = NZB(15)
      IAB2  = NZB(9)
      IF(NFB .GT. 0) READ(NFB) LE,(M(IAB4+I-1),I=1,LE)
      NTYB  = M(IAB2)
      NOE   = M(IAB2+6)
      NTDL  = M(IAB2+9)
      NDIM  = M(NZCOOR(9)+2)
      NDSM  = M(IAB2+2)
      CALL TYPMOT(NTYB,NBREMO)
      LE = NTDL*NBREMO*2
      NZB(16)=LE
      IADR = IAB4
      IAB4 = 0
      CALL READRE(NTYB,'NTB4',IAB4,LE,M,NSORTI)
      IF(NTYB.EQ.2)THEN
           DO 25 I=1,NTDL
           XM(IAB4+2*(I-1))  = XM(IADR + NDSM*(I-1)+NSM-1)
  25       CONTINUE
      ELSE
           IADRD =(IADR+1)/2
           IABD4 =(IAB4+1)/2
           DO 26 I=1,NTDL
           DM(IABD4+2*(I-1)) = DM(IADRD + NDSM*(I-1)+NSM -1)
  26       CONTINUE
      ENDIF
C
C    RESTAURATION DE TAE
C    -------------------
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE)
C      IATAE4  = NZTAE(15)    OPTIM
      IATAE2  = NZTAE(9)
      NNOMAX  = M(IATAE2+3)
      ND      = M(IATAE2+4)
      NOT1    = M(IATAE2+11)
C
C    CREATION DE NDL1 SI ND = 0
C    --------------------------
         NFNDL1 = 0
         NINDL1 = 0
         NNDL1  = 0
         IANDL1 = 0
         NENDL1 = 0
         LNDL1  = 0
         NNPSEG = NOE + 10
         IF ( ND .EQ. 0 ) THEN
C        ------  INITIALISATION COMMON ALNDL1 POUR PREPAC  -----
         CALL CONDL1(M,NNPSEG,NFMAIL,NIMAIL,NFNDL1,NINDL1,
     +               LNOET,NNOMAX,ND,NDLMAX)
         END IF
C
C APPEL DU MODULE PREPAC  = > S.D. MUA INCOMPLETE PAS DE MATRICE A
C ----------------------
         NCODST = 1
C         NFMUAE = 0    OPTIM
C         NIMUAE = 0    OPTIM
         NTMUA  = 0
         NFBDCL = 0
         NIBDCL = 0
         NDSM   = 2
         NCLRL  = 0
         NFMUAS = 0
         NIMUAS = 0
         CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTYB,NFMAIL,NIMAIL,
     +           NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUAS,NIMUAS,NTMUA,LBDP,
     +           LBDPDL,LNDLMU,LLA,LLB)
C
C    TABLEAU NMEM : BOUCLE SUR LE TYPE DE NOEUD
C                   BOUCLE SUR LES INCONNUES VARIATION.
C                   - LES MNEMONIQUES DES D.L. ASSOCIES.
C                   FIN DES 2 BOUCLES.
C    TABLEAU INDI : INDI(K) = SOMME (POUR J = 1,K-1) DES
C                   D.L. ASSOCIES AU J-EM TYPE DE NOEUD.
C    ----------------------------------------------------
      NTYNOE = M(IATYN2 + 1)
      NDLMAX = M(IATYN2 + 8)
      IAMNEM = 0
      LMNEM  = NTYNOE * NDLMAX
      CALL READRE(4,'MNEM',IAMNEM,LMNEM,M,NSORTI)
      IAINDI = 0
      LINDI  = NTYNOE + 1
      CALL READRE(1,'INDI',IAINDI,LINDI,M,NSORTI)
C  ---   INITIALISATIONS
      N      = 0
      NDLSOM = 0
      DO 1 I = 1 , LINDI
        M(IAINDI + I - 1) = 0
    1 CONTINUE
C  ---   REMPLIR LES TABLEAUX INDI ET MNEM
      DO 4 NTY = 1,NTYNOE
        NBINCV = M(IAMAI5+NTY-1)
        DO 3 J   = 1,NBINCV
          N = N + 1
          NDLJ = M(IATYN4+N)
          M(IAINDI + NTY) =  M(IAINDI + NTY) + NDLJ
          DO 2 K = 1 , NDLJ
            N = N + 1
            M(IAMNEM + NDLSOM + K - 1) = M(IATYN4 + N)
    2     CONTINUE
          N = N + 1
          NDLSOM = NDLSOM + NDLJ
    3   CONTINUE
          M(IAINDI + NTY) =  M(IAINDI + NTY) +  M(IAINDI + NTY - 1 )
    4 CONTINUE
C  --       --------------------------------       --
C  --       CALCUL A CHAQUE DEGRE DE LIBERTE       --
C  --       --------------------------------       --
      IF(NTYB .EQ. 5) GO TO 13
C
C  --    SIMPLE PRECISION  --
C
      IND = 0
      DO 12 I=1,NOE
         NUTYNO = M(IATYN7 + I - 1)
         MIN    = M(IAINDI + NUTYNO - 1) + 1
         MAX    = M(IAINDI + NUTYNO)
         DO 11 J = MIN , MAX
            IND     = IND + 1
            IA4DIM = IACOO4+NDIM*(I-1)
            IF (FONINT) THEN
               U      = SOLEX1(M,J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
            ELSE
               U      = SOLEX(J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
            END IF
            XM(IAB4+2*(IND-1))   = U - XM(IAB4+2*(IND-1))
            XM(IAB4+2*(IND-1)+1) = U
   11    CONTINUE
   12 CONTINUE
      GO TO 21
C
C  --  DOUBLE PRECISION  --
C
   13 IABD4 = (IAB4+1)/2
      IND = 0
      DO 20 I=1,NOE
         NUTYNO = M(IATYN7 + I - 1)
         MIN    = M(IAINDI + NUTYNO -1) + 1
         MAX    = M(IAINDI + NUTYNO)
         DO 19 J = MIN , MAX
            IND     = IND + 1
            IA4DIM = IACOO4+NDIM*(I-1)
            IF (FONINT) THEN
               DU     = SOLEX1(M,J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
            ELSE
               DU     = DSOLEX(J,M(IA4DIM),M(IA4DIM+1),M(IA4DIM+2))
            END IF
            DM(IABD4+2*(IND-1))  = DU - DM(IABD4+2*(IND-1))
            DM(IABD4+2*(IND-1)+1)= DU
   19    CONTINUE
   20 CONTINUE
C  --       ----------------------------       --
C  --        CALCUL DE LA NORME ENERGIE        --
C  --       ----------------------------       --
   21 CALL ASSMUA(M,NOT1,NFTAE,NITAE,NFNDL1,NINDL1,NFMUAS,NIMUAS,
     +            NFMUAS,NIMUAS)
C  --       ----------------------------       --
C  --           CALCUL DE A*(U-UH)             --
C  --       ----------------------------       --
      IAB = 0
      CALL READRE(NTYB,'BSN4',IAB,LE,M,NSORTI)
      IF (NTYB .GE. 5) GOTO 14
      CALL APBEBR(NCODST,M(IAMUA4),M(IAMUA5),M(IAB4),NDSM,NTDL, M(IAB))
      GOTO 15
   14 CALL APBEBD(NCODST,M(IAMUA4),M(IAMUA5),M(IAB4),NDSM,NTDL, M(IAB))
C
C    CALCUL DE L'ENERGIE ((U-UH)*A*(U-UH))
C    ET  IMPRESSION DU RESULTAT
C    -------------------------------------
   15 CONTINUE
C       LIGNA = NDSM    OPTIM
C      LIGNB = NTDL    OPTIM
      IF (NTYB.EQ.5)THEN
         IABD14 = (IAB4+1)/2
         IABD24 = (IAB +1)/2
         ENERGD = 0.
         ENERUD = 0.
         DO 16 I=1,NTDL
         ENERGD  = ENERGD+DM(IABD14+2*(I-1))*DM(IABD24+2*(I-1))
         ENERUD  = ENERUD+DM(IABD14+2*(I-1)+1)*DM(IABD24+2*(I-1)+1)
   16    CONTINUE
         WRITE(IMPRIM,910)SQRT(ENERGD),SQRT(ENERUD),
     +                    SQRT(ENERGD)/SQRT(ENERUD)
      ELSE
         ENERGS = 0.
         ENERUS = 0.
         DO 17 I=1,NTDL
         ENERGS  = ENERGS+XM(IAB4+2*(I-1))*XM(IAB+2*(I-1))
         ENERUS  = ENERUS+XM(IAB4+2*(I-1)+1)*XM(IAB+2*(I-1)+1)
   17    CONTINUE
         WRITE(IMPRIM,910)SQRT(ENERGS),SQRT(ENERUS),
     +                    SQRT(ENERGS)/SQRT(ENERUS)
      ENDIF
      WRITE(IMPRIM,920)
      END
