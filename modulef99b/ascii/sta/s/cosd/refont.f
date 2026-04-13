      SUBROUTINE REFONT(M,XM,NDSD,NDIM,NIMAIL,NIMAUX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SUBROUTINE REFONT : CREATION D UN SEUL TABLEAU A PARTIR DE DEUX
C  -----------------   TABLEAUX DE LA SD MAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M ,XM  : SUPER TABLEAU DE TRAVAIL
C  NDSD   : NOMBRE DE SOUS DOMAINES
C  NIMAIL : NIVEAU DE LA SD MAIL
C  NIMAUX : NIVEAU D'UNE SD MAIL AUXILIAIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : D LEROY PL GEORGE 1983
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C  ...................................................................
C  LES COMMUNS DE TRAVAIL ET DES SD
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),MCMAIL(64),NILAUX(3,21),IAD(20)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITR(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,N1020(1020)
      COMMON/ALMAIL/NEMAIL,
     +       NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +       NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     +       NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     +       NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     +       NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     +       NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     +       NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     +       NMAIL,IAMAIL,LMAIL
      EQUIVALENCE (MCMAIL(1),NEMAIL) , (NILAUX(1,1),NMAI1)
C
C     TROUVER LES ADRESSES DANS % DES TABLEAUX DE LA SD NIMAUX
C     --------------------------------------------------------
      CALL INICSD(M,'MAIL',NIMAUX,MCMAIL,67,NMAIY,IAMAIY)
      CALL TRTATA(MCMAIL(5),NILAUX(1,1),63)
      DO 50 J=1,20
         IAD(J) = NILAUX(2,J)
   50 CONTINUE
C
C     CHARGER LE COMMON AVEC LES DONNEES DE LA SD NIMAIL
C     --------------------------------------------------
      CALL INICSD(M,'MAIL',NIMAIL,MCMAIL,67,NMAIX,IAMAIX)
C
C     REFONTE POUR LE TABLEAU 2 :
C     -------------------------
C       MISE A JOUR DE NINCFV
C       ---------------------
        NINCFN = M(IAD(2)    + 1 )
        NINCFO = MAX( M(IAMAI2 + 1 ) , 1 )
C       NUMERO DES INCONNUES NOUVELLES           -- COM2 ------------
        IA2COM = 0
        L2COM  = NINCFN
        N2COM  = ICHAR4('COM2')
        CALL READRE(1,CHAR4(N2COM),IA2COM,L2COM,M,NRET)
C
        NIN = NINCFO
        DO 3 J=1,NINCFN
           DO 2 I=1,NINCFO
              ITEST = 0
              M(IA2COM + J - 1 ) = NIN + 1
              DO 1 K=1,4
                 NOLD = M(IAMAI4 + 4 * ( I - 1 ) + K - 1 )
                 NNEW = M(IAD(4) + 4 * ( J - 1 ) + K - 1 )
                 IF ( NOLD .NE. NNEW ) ITEST = ITEST + 1
    1         CONTINUE
              IF ( ITEST .EQ. 0 ) THEN
                 M(IA2COM + J - 1 ) = I
                 GO TO 3
                                  ELSE
C                 ITEST = 0   OPTIM
              END IF
    2      CONTINUE
           NIN = NIN + 1
    3   CONTINUE
        NINCFV = NIN
        M(IAMAI2 + 1 ) = NINCFV
C
C       MISE A JOUR DE NTYELM
C       ---------------------
C        NTYELN = M(IAD(2) + 2 )    OPTIM
C       NTYELN = 1 OF COURSE !
        NTYELO = MAX( M(IAMAI2 + 2 ) , 1 )
C       NUMERO DES INCONNUES NOUVELLES           -- COM3 ------------
        IA3COM = 0
        L3COM  = 1
        N3COM  = ICHAR4('COM3')
        CALL READRE(1,CHAR4(N3COM),IA3COM,L3COM,M,NRET)
C
        NTY = NTYELO
        DO 4 I=1,NTYELO
           M(IA3COM ) = NTY + 1
           NOLD = M( IAMAIB + 4 * I - 1 )
           NNEW = M( IAD(11)   + 3 )
           IF ( NOLD .NE. NNEW ) GO TO 4
           M(IA3COM ) = I
           GO TO 5
    4   CONTINUE
        NTY = NTY + 1
    5   CONTINUE
        NTYELM = NTY
        M(IAMAI2 + 2 ) = NTYELM
C
C       MISE A JOUR DE NTYNOE
C       ---------------------
        NTYNON = M(IAD(2) + 4 )
        NTYNOO = MAX( M(IAMAI2 + 4 ) , 1 )
        NTY   = NTYNOO
C       NUMERO DES INCONNUES NOUVELLES           -- COM4 ------------
        IA4COM = 0
        L4COM  = NTYNON
        N4COM  = ICHAR4('COM4')
        CALL READRE(1,CHAR4(N4COM),IA4COM,L4COM,M,NRET)
C
        DO 10 J=1,NTYNON
           M(IA4COM + J - 1 ) = NTY + 1
           DO 9 I=1,NTYNOO
              NOLD = M( IAMAI5 + I - 1 )
              NNEW = M(IAD(5) + J - 1 )
              IF ( NOLD .NE. NNEW ) GO TO 9
              NL = NNEW
              CALL LONGTM(M,IAD(5),J,IDECN)
              CALL LONGTM(M,IAMAI5,I,IDECO)
              DO 8 K=1,NL
C--TECHSONIC : TEST SUR LE NUMERO DE L'INCONNUE VARIATIONNELLE
                 NOLD = M( IAMAI6 + IDECO + K - 1 )
                 NNEW = M( IAD(6) + IDECN + K - 1 )
                 NNEW = M( IA2COM + NNEW - 1 )
C----
                 IF ( NOLD .NE. NNEW ) GO TO 9
                 DO 7 L=1,NL
                    NOLD = M( IAMAI7 + IDECO + L - 1 )
                    NNEW = M( IAD(7) + IDECN + L - 1 )
                    IF ( NOLD .NE. NNEW ) GO TO 9
C--TECHSONIC : CORRECTION SUR LE DECALAGE
C                    CALL LONGTM(M,IAMAI7,IDECO+L-1,JDECO)
C                    CALL LONGTM(M,IAD(7),IDECN+L-1,JDECN)
                    CALL LONGTM(M,IAMAI7,IDECO+L,JDECO)
                    CALL LONGTM(M,IAD(7),IDECN+L,JDECN)
C-----
                    NB = NNEW
                    DO 6 LL=1,NB
                       NOLD = M( IAMAI8 + JDECO + LL - 1 )
                       NNEW = M( IAD(8) + JDECN + LL - 1 )
                       IF ( NOLD .NE. NNEW ) GO TO 9
    6               CONTINUE
    7            CONTINUE
    8         CONTINUE
              M(IA4COM + J - 1 ) = I
              GO TO 10
    9      CONTINUE
           NTY = NTY + 1
   10   CONTINUE
        NTYNOE = NTY
        M(IAMAI2 + 4 ) = NTYNOE
C
C       MISE A JOUR DE NCACAR
C       ---------------------
        NCACAO = M(IAMAI2 + 6 )
        NCACAN = M(IAD(2) + 6 )
        NCACAR = MAX( NCACAO , NCACAN )
        M(IAMAI2 + 6 ) = NCACAR
        IF ( NCACAR .EQ. 0 ) GO TO 16
C
C       MISE A JOUR DE NTYPOI
C       ---------------------
        NTYPON = M(IAD(2) + 5 )
        NTYPOO = MAX( M(IAMAI2 + 5 ) , 1 )
        NTY = NTYNOO
C       NUMERO DES INCONNUES NOUVELLES           -- COM5 ------------
        IA5COM = 0
        L5COM  = NTYPON
        N5COM  = ICHAR4('COM5')
        CALL READRE(1,CHAR4(N5COM),IA5COM,L5COM,M,NRET)
C
        DO 13 J=1,NTYPON
           M(IA5COM + J - 1 ) = NTY + 1
           DO 12 I=1,NTYPOO
              ITEST = 0
              NOLD = M( IAMAI9 + I - 1 )
              NNEW = M( IAD(9) + J - 1 )
              IF ( NOLD .NE. NNEW ) GO TO 12
              NBRE = NOLD
              CALL LONGTM(M,IAMAI9,I,IDECO)
              CALL LONGTM(M,IAD(9),J,IDECN)
              DO 11 K=1,NBRE
                 NOLD = M( IAMAIA  + IDECO + K - 1 )
                 NNEW = M( IAD(10) + IDECN + L - 1 )
                 IF ( NNEW .NE. NOLD ) GO TO 11
                 ITEST = ITEST + 1
   11         CONTINUE
              IF ( ITEST .EQ. 0 ) THEN
                 M(IA5COM + J - 1 ) = I
                 GO TO 13
                                  ELSE
C                 ITEST = 0   OPTIM
              END IF
   12      CONTINUE
           NTY = NTY + 1
   13   CONTINUE
        NTYPOI = NTY
        GO TO 17
   16   NTYPOI = 1
   17   CONTINUE
        M( IAMAI2 + 5 ) = NTYPOI
C
C       MISE A JOUR DE NCOPNP
C       ---------------------
        NCOPNO = M(IAMAI2 + 7 )
        NCOPNN = M(IAD(2) + 7 )
        NCOPNP = MIN( NCOPNO , NCOPNN )
        M(IAMAI2 + 7 ) = NCOPNP
C
C       MISE A JOUR DE NMMAM
C       --------------------
        NDSS  = MAX(NDSD,1)
        NMMAM = 4 + 32 * NDSS
        M(IAMAI2 + 8 ) = NMMAM
C
C       MISE A JOUR DE NMMAEL ( PLUS TARD )
C       ---------------------
C       MISE A JOUR DE LMAIL  ( PLUS TARD )
C       --------------------
C       REFONTE POUR LE TABLEAU 4 :
C       -------------------------
        DO 20 J=1,NINCFN
           NNEW = M( IA2COM + J - 1 )
           IF ( NNEW .GT. NINCFO ) THEN
              IA04 = IAD(4) + 4 * ( J - 1 )
              CALL T1T2PL(M,1,IA04,4,NMAI4,IAMAI4,LMAI4)
           END IF
   20   CONTINUE
C
C       REFONTE POUR LES TABLEAUX 5 6 7 ET 8 :
C       ------------------------------------
        DO 21 J=1,NTYNON
           NNEW = M(IA4COM + J - 1 )
           IF ( NNEW .GT. NTYNOO ) THEN
              IA05 = IAD(5) + J - 1
              NB = M(IA05)
              CALL T1T2PL(M,1,IA05,1,NMAI5,IAMAI5,LMAI5)
              CALL LONGTM(M,IAD(5),J,IDEC)
              IA06 = IAD(6) + IDEC
              CALL T1T2PL(M,1,IA06,NB,NMAI6,IAMAI6,LMAI6)
              IA07 = IAD(7) + IDEC
              CALL T1T2PL(M,1,IA07,NB,NMAI7,IAMAI7,LMAI7)
              CALL LONGTM(M,IAD(7),IDEC+1,JDEC)
              IA08 = IAD(8) + JDEC
              CALL LONGTM(M,IA07,NB+1,JDEC)
              CALL T1T2PL(M,1,IA08,JDEC,NMAI8,IAMAI8,LMAI8)
           END IF
   21   CONTINUE
C
C       REFONTE POUR LES TABLEAUX 9 ET A :
C       --------------------------------
        IF ( NCACAN .EQ. 0 ) GO TO 23
        DO 22 J=1,NTYPON
           NNEW = M(IA5COM + J - 1 )
           IF ( NNEW .GT. NTYPOO ) THEN
              IA09 = IAD(9) + J - 1
              CALL T1T2PL(M,1,IA09,1,NMAI9,IAMAI9,LMAI9)
              CALL LONGTM(M,IAD(9),J,IDEC)
              NB = M(IA09)
              IA010 = IAD(10) + IDEC
              CALL T1T2PL(M,1,IA010,NB,NMAIA,IAMAIA,LMAIA)
           END IF
   22   CONTINUE
   23   CONTINUE
C
C       REFONTE POUR LES TABLEAUX B C D E ET F :
C       --------------------------------------
        NNEW = M( IA3COM )
        IF ( NNEW .GT. NTYELO ) THEN
           CALL T1T2PL(M,1,IAD(11),4,NMAIB,IAMAIB,LMAIB)
           CALL T1T2PL(M,1,IAD(12),1,NMAIC,IAMAIC,LMAIC)
           CALL T1T2PL(M,1,IAD(13),1,NMAID,IAMAID,LMAID)
           CALL T1T2PL(M,1,IAD(14),1,NMAIE,IAMAIE,LMAIE)
           CALL T1T2PL(M,1,IAD(15),1,NMAIF,IAMAIF,LMAIF)
C
C       REFONTE POUR LES TABLEAUX G H ET I :
C       ----------------------------------
           M(IAD(16)) = M(IAD(16)) + LMAIJ
           CALL T1T2PL(M,1,IAD(16),1,NMAIG,IAMAIG,LMAIG)
           M(IAD(17)) = M(IAD(17)) + LMAIJ
           CALL T1T2PL(M,1,IAD(17),1,NMAIH,IAMAIH,LMAIH)
           M(IAD(18)) = M(IAD(18)) + LMAIJ
           CALL T1T2PL(M,1,IAD(18),1,NMAII,IAMAII,LMAII)
C
C       REFONTE POUR LE TABLEAU J :
C       -------------------------
           IA19 = IAD(19)
           M( IA19 ) = M( IA19 ) + LMAIK
           NBRNOE  = M(IAD(13))
           DO 24 J=1,NBRNOE
                 M( IA19 + J ) = M( IA4COM + M( IA19 + J ) - 1 )
   24      CONTINUE
           NBRPOI  = M(IAD(14))
           IA19 = IAD(19) + NBRNOE + 1
           M( IA19 ) = M( IA19 ) + LMAIK
           IF ( NCACAR .NE. 0 ) THEN
              DO 25 J=1,NBRPOI
                    M( IA19 + J ) = M( IA5COM + M( IA19 + J ) - 1 )
   25         CONTINUE
           END IF
           NB = 2 + M(IAD(13)) + M(IAD(14)) + 3 * M(IAD(15))
           CALL T1T2PL(M,1,IAD(19),NB,NMAIJ,IAMAIJ,LMAIJ)
C
C       REFONTE POUR LE TABLEAU K :
C       -------------------------
           NB = NDIM * ( M(IAD(13)) + M(IAD(14)) )
           CALL T1T2PL(M,2,IAD(20),NB,NMAIK,IAMAIK,LMAIK)
        END IF
C
      CALL TUER(CHAR4(N2COM),M)
      CALL TUER(CHAR4(N3COM),M)
      CALL TUER(CHAR4(N4COM),M)
      IF ( NCACAR .NE. 0 ) CALL TUER(CHAR4(N5COM),M)
      END
