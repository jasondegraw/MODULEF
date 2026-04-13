      SUBROUTINE DOMAIL(M,XM,MD,XD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   DOMAIL : CREATION DES TABLEAUX MAI2,4,5,7,8,9,A DE LA SD MAIL
C   ------   APPEL DE LA BIBLIOTHEQUE D'ELEMENTS
C            EN FAIT ON NE CREE QUE DES SOUS PARTIE DE CES TABLEAUX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M,XM   : SUPER TABLEAU DE TRAVAIL
C  MD,XD  : DONNEES  PAR LE SOUS PROGRAMME DT'ELEM'
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : D LEROY  PL GEORGE 1983
C  ...................................................................
C  LES COMMONS DE TRAVAIL ET DES SD
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),MD(*),XD(*)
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
      COMMON/ALNOPO/NENOPO,
     +       NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,NNOP2,IANOP2,LNOP2,
     +       NNOP3,IANOP3,LNOP3,NNOP4,IANOP4,LNOP4,NNOP6,IANOP6,LNOP6
       COMMON/THELA1/NNR,NOPOEX,NMTMAX,NDIM
  100 FORMAT(' DOMAIL : NOM DE L ELEMENT : ',3A4,' NUMERO DE CODE : ',
     +       I6/)
  200 FORMAT(/,' %% ERREUR DOMAIL : M DE TAILLE INSUFFISANTE ')
C
C    LE TABLEAU 2  ===> MAI2 :
C    -----------------------
      NDIM1  = MD(10)
      NINCFV = MD(11)
      NTYNOE = MD(12)
      NTYPOI = MD(13)
      NCACAR = MD(14)
      NCOPNP = MD(15)
      IF ( NOPOEX .NE. 0 ) THEN
C        MAILLAGE DONNE PAR LA SD NOPO
         NNR    = M(IANOP2+1)
      END IF
      M(IAMAI2+1) = NINCFV
      M(IAMAI2+2) = 1
      M(IAMAI2+3) = NNR
      M(IAMAI2+4) = NTYNOE
      M(IAMAI2+5) = NTYPOI
      M(IAMAI2+6) = NCACAR
      M(IAMAI2+7) = NCOPNP
      IF ( IMPRE .LT. 0 ) WRITE (IMPRIM,100) MD(2),MD(3),MD(4),MD(5)
C
C    LE TABLEAU 4  ===> MAI4 :
C    -----------------------
      IA = 16
      NINCF4 = 4 * NINCFV
      IAMAI4 = 0
      LMAI4  = NINCF4
      CALL READRE(1,CHAR4(NMAI4),IAMAI4,LMAI4,M,NRET)
      CALL TRTATA(MD(IA),M(IAMAI4),NINCF4)
      IA = IA + NINCF4
C
C    LE TABLEAU 5  ===> MAI5 :
C    -----------------------
      IAMAI5 = 0
      LMAI5  = NTYNOE
      CALL READRE(1,CHAR4(NMAI5),IAMAI5,LMAI5,M,NRET)
      CALL TRTATA(MD(IA),M(IAMAI5),NTYNOE)
      IA = IA + NTYNOE
C
C    LES TABLEAUX 6 ET 7 ===> MAI6 ET MAI7 :
C    -------------------------------------
      IAMAI6 = 0
      CALL LONGTM(M,IAMAI5,NTYNOE,LMAI6)
      LMAI6  = LMAI6 + M( IAMAI5 + NTYNOE - 1 )
      CALL READRE(1,CHAR4(NMAI6),IAMAI6,LMAI6,M,NRET)
      IAMAI7 = 0
      LMAI7  = LMAI6
      CALL READRE(1,CHAR4(NMAI7),IAMAI7,LMAI7,M,NRET)
      I = 1
      DO 2 J=1,NTYNOE
         NINC = M(IAMAI5+J-1)
         DO 2 K=1,NINC
            M(IAMAI6+I-1) = MD(IA)
            IA = IA + 1
            M(IAMAI7+I-1) = MD(IA)
            IA = IA + 1
            I  = I + 1
    2 CONTINUE
C
C    LE TABLEAU 8  ===> MAI8 :
C    -----------------------
      IAMAI8 = 0
      CALL LONGTM(M,IAMAI7,LMAI6,LMAI8)
      LMAI8  = LMAI8 + M(IAMAI7 + LMAI6 - 1 )
      CALL READRE(1,CHAR4(NMAI8),IAMAI8,LMAI8,M,NRET)
      I = 1
      IDEC = 0
      DO 3 J=1,NTYNOE
         NINC = M(IAMAI5+J-1)
         DO 3 K=1,NINC
            NBDL = M(IAMAI7+IDEC)
            IDEC = IDEC + 1
            DO 3 L=1,NBDL
               M(IAMAI8+I-1) = MD(IA)
               IA = IA + 1
               I  = I + 1
    3 CONTINUE
      IF ( NCACAR .NE. 0 ) THEN
C
C       LE TABLEAU 9  ===> MAI9 :
C       -----------------------
         IAMAI9 = 0
         LMAI9  = NTYPOI
         CALL READRE(1,CHAR4(NMAI9),IAMAI9,LMAI9,M,NRET)
         CALL TRTATA(MD(IA),M(IAMAI9),NTYPOI)
         IA = IA + NTYPOI
C
C       LE TABLEAU A  ===> MAIA :
C       -----------------------
         IAMAIA = 0
         CALL LONGTM(M,IAMAI9,NTYPOI,LMAIA)
         LMAIA  = LMAIA + M(IAMAI9 + NTYPOI - 1 )
         CALL READRE(1,CHAR4(NMAIA),IAMAIA,LMAIA,M,NRET)
         I = 1
         DO 4 J=1,NTYPOI
            NMNEMO = M(IAMAI9+J-1)
            DO 4 K=1,NMNEMO
               M(IAMAIA+I-1) = MD(IA)
               IA = IA + 1
               I  = I + 1
    4    CONTINUE
      END IF
C
C    LES TABLEAUX B ---> I  ===> MAIB ---> MAII :
C    ------------------------------------------
      CALL TRTATA(MD(2),M(IAMAIB),4)
      NCGE   = MD(6)
      M(IAMAIC) = NCGE
      NBRNOE = MD(7)
      M(IAMAID) = NBRNOE
      NBPOI  = MD(8)
      M(IAMAIE) = NBPOI
      NTAB   = MD(9)
      M(IAMAIF) = NTAB
C
C    LES TABLEAUX G,H,I,J ET K ===> MAIG,H,I,J ET MAIK :
C    -------------------------------------------------
C    ADRESSAGE DE MAIJ ET MAIK . MAXTAM PUIS AJUSTAGE
      CALL MAXTAM(M,IAMAJK,LMAIJK)
      CALL READRE(2,CHAR4(NMAIK),IAMAJK,LMAIJK,M,NRET)
      LMAIK  = LMAIJK / 2
      IAMAIK = IAMAJK
      LMAIJ  = LMAIJK - LMAIK
      IAMAIJ = IAMAIK + LMAIK
      IMAIJS = IAMAIJ
      IMAIKS = IAMAIK
      LMAIJS = LMAIJ
      LMAIKS = LMAIK
C
      LMAIJ  = 0
      LMAIK  = 0
      IAJ    = IAMAIJ
      IAK    = IAMAIK
C
      M(IAMAIG) = 0
      M(IAJ   ) = 0
      IAJ = IAJ + 1
      LMAIJ = LMAIJ + 1
      IB = 2
      DO 6 J=1,NBRNOE
         M(IAJ   ) = MD(IA)
         IA    = IA + 1
         IAJ   = IAJ + 1
         LMAIJ = LMAIJ + 1
         CALL TRTATA(XD(IB),M(IAK),NDIM1)
         IB    = IB + NDIM1
         IAK   = IAK + NDIM1
         LMAIK = LMAIK + NDIM1
         NCS = NDIM - NDIM1
         IF ( NCS .NE. 0 ) THEN
            DO 5 K=1,NCS
               XM(IAK+K-1) = 0.
    5       CONTINUE
         LMAIK = LMAIK + NCS
         IAK   = IAK + NCS
         END IF
    6 CONTINUE
C
      M(IAMAIH) = IAJ - IMAIJS
      M(IAJ   ) = IAK - IMAIKS
      IAJ   = IAJ + 1
      LMAIJ = LMAIJ + 1
      DO 8 J=1,NBPOI
         M(IAJ   ) = MD(IA)
         IA    = IA + 1
         IAJ   = IAJ + 1
         LMAIJ = LMAIJ + 1
         CALL TRTATA(XD(IB),M(IAK),NDIM1)
         IB    = IB + NDIM1
         IAK   = IAK + NDIM1
         LMAIK = LMAIK + NDIM1
         IF ( NCS .NE. 0 ) THEN
            DO 7 K=1,NCS
               XM(IAK+K-1) = 0.
    7       CONTINUE
            IAK   = IAK + NCS
            LMAIK = LMAIK + NCS
         END IF
    8 CONTINUE
C
      M(IAMAII) = IAJ - IMAIJS
      NMOTE = 0
      IF ( NTAB .GT. 0 ) THEN
         DO 10 J=1,NTAB
            M(IAJ   ) = MD(IA)
            IA = IA + 1
            KK = MD(IA)
            M(IAJ+1) = KK
            CALL TRTATA(MD(IA),M(IAJ+2),KK)
            IA = IA + KK
            NMOT = 1
            DO 9 K=1,KK
               NMOT = NMOT * M(IAJ+K+1)
    9       CONTINUE
            IF ( M(IAJ) .EQ. 5 ) NMOT  = NMOT*2
            IF ( M(IAJ) .EQ. 7 ) NMOT  = NMOT*4
            NMOTE = NMOTE + NMOT
            IAJ   = IAJ + 2 + KK
            LMAIJ = LMAIJ + 2 + KK
   10    CONTINUE
      END IF
      IF ( NOPOEX .EQ. 0 ) GO TO 11
      IF ( NCGE.LE.1  .OR.  NCGE.GT.10 ) GO TO 11
      M(IAJ       ) = 1
      M(IAJ   + 1 ) = 1
      M(IAJ   + 2 ) = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE) + 1
      NMOTE = NMOTE + M(IAJ  + 2 )
C      IAJ   = IAJ + 3    OPTIM
      LMAIJ = LMAIJ + 3
      M(IAMAIF) = M(IAMAIF) + 1
   11 CONTINUE
C
C LORSQUE L ELEMENT EST FRONTALIER LE TABLEAU DES NOS DES FRONTIERES
C DES COTES ET DES SOMMETS EST AJOUTE
C
      NMTMAX = MAX(NMTMAX,NMOTE)
C
C    COMPARAISON DES LONGUEURS UTILISEES ET DISPONIBLES
C    --------------------------------------------------
      IF ( LMAIJS .LT. LMAIJ  .OR.  LMAIKS .LT. LMAIK ) THEN
         WRITE (IMPRIM,200)
         STOP
      END IF
C
C    READRESSER MAIJ ET MAIK
C    -----------------------
      CALL READRE(2,CHAR4(NMAIK),IAMAIK,LMAIK,M,NRET)
      IASAUV = IAMAIJ
      IAMAIJ = 0
      CALL READRE(1,CHAR4(NMAIJ),IAMAIJ,LMAIJ,M,NRET)
      CALL TRTATA(M(IASAUV),M(IAMAIJ),LMAIJ)
      END
