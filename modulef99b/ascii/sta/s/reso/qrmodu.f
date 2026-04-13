      SUBROUTINE QRMODU(M,NIVO,ALPHA,NCL,NFATRI,NIATRI,NFMUA,NIMUA,
     +                  NFNDL1,NINDL1,NFBDCL,NIBDCL,NFVVPR,NIVVPR,
     +                  NTVVPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER TOUTES LES VALEURS,EVENTUELLEMENT LES VECTEURS PROPRES
C  ---   DU PROBLEME GENERALISE (A -L * B) * X =0
C        PAR RETOUR AU PROBLEME STANDART (K - L * I) * Y =0
C        AVEC K =(L)**-1  * A * (L)**-T
C            I MATRICE IDENTITE
C            Y =TL  *  X
C            B = L  *  TL
C       TRIDIAGONALISATION PAR LA METHODE DE HOUSEHOLDER
C       CALCUL DES VALEURS PROPRES PAR LA METHODE QR
C       EVENTUELLEMENT REMONTEE AUX VALEURS PROPRES INITIALES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  M      : SUPER TABLEAU DE TRAVAIL
C  NIVO   : 0  CALCULE SEULEMENT LES VALEURS PROPRES
C           1  CALCULE LES VALEURS ET LES VECTEURS PROPRES
C  ALPHA  : PARAMETRE DE TRANSLATION
C  NCL    : 0 PAS DE CONDITION AUX LIMITES , 1 SINON
C  NF(NI)SD : INDICATEUR DE SUPPORT ET NIVEAU DES SD ATRI MUA NDL1
C              BDCL ET VVPR ( OUT )
C   Z      NCLRL DOIT ETRE =0
C  NTVVPR : NOMBRE DE TABLEAUX ASSOCIES A LA SD VVPR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : F.FORGES LAN189 PARIS DECEMBRE 1977 A.PERRONNET
C  MODIFICATION : AOUT 90 +
C  MODIF PS 1996
C  ...................................................................
      CHARACTER*4 CHAR4
      DOUBLE PRECISION SECON,DINFO
      DIMENSION M(*),NZATRI(16),NZMUA(19),NZVVPR(16),NZBDCL(22)
  100 FORMAT(1X,78('&')/' MODULE QRMODU : ',20A4/)
  110 FORMAT(' OPTION DE CALCUL                      (NIVO) : ',I6/
     +       ' PRESENCE DE BLOCAGES (1) OU NON (0)    (NCL) : ',I6/
     +       ' TRANSLATION ( K + TETA * M )          (TETA) : ',G15.7/
     +       ' S.D.E. ATRI (RIGIDITE)    (NFATRI ET NIATRI) : ',2I6/
     +       ' S.D.E. MUA (MASSE)        (NFMUA  ET NIMUA ) : ',2I6/
     +       ' S.D.E. NDL1               (NFNDL1 ET NINDL1) : ',2I6/
     +       ' S.D.E. BDCL               (NFBDCL ET NIBDCL) : ',2I6/
     +       ' S.D.S. VVPR               (NFVVPR ET NIVVPR) : ',2I6/)
  120 FORMAT(' FIN DU MODULE QRMODU '/1X,78('&')/)
  130 FORMAT(' %% ERREUR QRMODU : TYPE DE ATRI : ',I3,' DE MUA : ',
     +       ' INCOMPATIBLE ')
  140 FORMAT(' %% ERREUR QRMODU : CODE DE STOCKAGE : ',I3,
     +       ' AU LIEU DE 1')
  150 FORMAT(' ** WARNING QRMODU : PAS DE STOCKAGE SUR FICHIER ')
  160 FORMAT(' NOMBRE TOTAL DE D.L.      :',I6/
     +       ' NOMBRE D.L. BLOQUES       ;',I6/
     +       ' NOMBRE RELATIONS LINEAIRES:',I6)
  170 FORMAT(' NOMBRE DE DL LIBRES :',I7)
  200 FORMAT(' TEMPS QRMODR', E13.6 )
  210 FORMAT(' TEMPS QRMODD', E13.6 )
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
      IF (IMPRE.NE.0) WRITE (IMPRIM,100)
      IF (IMPRE.GE.2) WRITE (IMPRIM,110) NIVO,NCL,ALPHA,NFATRI,NIATRI,
     +                                   NFMUA,NIMUA,NFNDL1,NINDL1,
     +                                   NFBDCL,NIBDCL,NFVVPR,NIVVPR
C
C     ADRESSAGE DE LA SD ATRI
C     -----------------------
C
      CALL SDREST(M,'ATRI',NFATRI,NIATRI,NZATRI,16,NCATRI,ICATRI)
      IF (NFATRI.GT.0) THEN
         READ (NFATRI) LE,(M(M(ICATRI+14)+I-1),I=1,LE)
         M(ICATRI) = M(ICATRI)+1
      ENDIF
      IAATR2 = M(ICATRI+8)
      NTYT   = M(IAATR2)
C      ND     = M(IAATR2+8)     OPTIM
      NOE    = M(IAATR2+9)
      NOE1   = NOE+1
C      NTDL   = M(IAATR2+10)     OPTIM
      NCOL   = M(IAATR2+5)
C
C     ADRESSAGE DE LA SD MUA
C     ----------------------
C
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,
     +                  NCMUA,ICMUA)
      IF (NFMUA.GT.0) THEN
         READ (NFMUA) LE,(M(M(ICMUA+17)+I-1),I=1,LE)
         M(ICMUA) = M(ICMUA)+1
      ENDIF
      IAMUA2 = M(ICMUA+8)
      NCODST = M(IAMUA2+5)
      NTYT1  = M(IAMUA2)
C      LBDPDL = M(IAMUA2+7)    OPTIM
      ND     = M(IAMUA2+8)
      NOE    = M(IAMUA2+9)
      NTDL   = M(IAMUA2+10)
      IMUA   = M(ICMUA+14)
      IAAA   = M(ICMUA+17)
C
C     VERIFICATIONS
C     -------------
C
      IF (NTYT.NE.NTYT1) THEN
         WRITE (IMPRIM,130) NTYT,NTYT1
         STOP
      ENDIF
C
      IF (NCODST.LT.0) THEN
         WRITE (IMPRIM,140) NCODST
         STOP
      ENDIF
C
C     INITIALISATION DE LA SD NDL1
C     ----------------------------
C
      IA = LRNDL1(1,M,ND,NOE1,NFNDL1)
C
C     INITIALISATION DE LA S.D VVPR
C     -----------------------------
C
C     TABLEAU VVP0 EVENTUELLEMENT VVP1 ET TABLEAUX ASSOCIES
C
      CALL INICSD(M,'VVPR',NIVVPR,NZVVPR,16,NCVVPR,ICVVPR)
      CALL SAUCSD(M,'VVPR',NIVVPR,M(ICVVPR),16,NCVVPR,ICVVPR)
      DO 1 I=1,16
         M(ICVVPR+I-1) = NZVVPR(I)
 1    CONTINUE
      M(ICVVPR+3) = 32
      CALL READRE(1,CHAR4(M(ICVVPR+1)),M(ICVVPR+2),M(ICVVPR+3),M,LL)
      CALL INTAB0('VVPR',NIVVPR,NTVVPR,M(M(ICVVPR+2)))
      IF (NTVVPR.GT.0) CALL COTASD(M,NTVVPR,NTVVPR,M(ICVVPR+4),
     +                             M(ICVVPR+5),M(ICVVPR+6))
C
C     TABLEAU VVP2
C
      M(ICVVPR+9) = MAX(M(ICVVPR+9),7)
      CALL READRE(1,CHAR4(M(ICVVPR+7)),M(ICVVPR+8),M(ICVVPR+9),M,LL)
      IAVVP2 = M(ICVVPR+8)
      M(IAVVP2)   = NTYT
      M(IAVVP2+1) = NTDL
      M(IAVVP2+2) = NTYT
      M(IAVVP2+3) = 0
      M(IAVVP2+4) = 0
      M(IAVVP2+5) = 1
      M(IAVVP2+6) = 0
      IF (NIVO.NE.0) THEN
         M(IAVVP2+6) = 1
         M(IAVVP2+3) = NTDL
      ENDIF
      NVALPR = M(IAVVP2+1)
      NCVEPR = M(IAVVP2+3)
      NEBER  = M(IAVVP2+4)
C      NEXVEC = M(IAVVP2+6)     OPTIM
      CALL TYPMOT(NTYT,NBREMO)
C
C     TABLEAU VVP3
C
      M(ICVVPR+12) = MAX(M(ICVVPR+12),NBREMO*NVALPR*(NEBER+1))
      CALL READRE(NTYT,CHAR4(M(ICVVPR+10)),M(ICVVPR+11),M(ICVVPR+12),M,
     +            LL)
C
C     TABLEAU VVP4
C
      IF (NIVO.EQ.1) THEN
         M(ICVVPR+15) = MAX(M(ICVVPR+15),NVALPR*NCVEPR*NBREMO)
         CALL READRE(NTYT,CHAR4(M(ICVVPR+13)),M(ICVVPR+14),M(ICVVPR+15),
     +               M,LL)
      ENDIF
C
C     CREATION DES TABLEAUX DE TRAVAIL
C     --------------------------------
C
      IAMATR = 0
      LMATR  = NTDL*NTDL*NBREMO
      CALL READRE(NTYT,':MAT',IAMATR,LMATR,M,LL)
      IAWW   = 0
      LWW    = 3*NVALPR*NBREMO
      IF (NIVO.GE.1) LWW = 5*NBREMO*NVALPR
      CALL READRE(NTYT,':WW ',IAWW,LWW,M,LL)
C
C     PRISE EN COMPTE DES CONDITIONS AUX LIMITES
C     ------------------------------------------
C
      IF (NCL.EQ.1) THEN
         NIV    = 4
         NF0    = 0
         IAVABL = 0
         LVABL  = 0
         IANOBL = 0
         LNOBL  = 0
         CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,NCBDCL,ICBDCL)
         CALL DLBLOQ(M,NFNDL1,ND,NOE,NFBDCL,NIBDCL,':NOD',IANOBL,LNOBL,
     +               ':VAB',IAVABL,LVABL,NZBDCL(2))
         IABDC2 = M(ICBDCL+8)
         NCLRL  = M(IABDC2+2)
         WRITE (IMPRIM,160) NTDL,LNOBL,NCLRL
C
C        PRISE EN COMPTE DES CONDITIONS AUX LIMITES
C        S'IL EXISTE DES RELATIONS LINEAIRES
C        ------------------------------------------
C
         IF (NCLRL.GT.0) THEN
C
C        SUR LA MASSE (B)
            IF (NCODST.EQ.0) THEN
               WRITE (IMPRIM,*) ' ERREUR : MATRICE DE MASSE DIAGONALE'
               WRITE (IMPRIM,*) '   REVOIR LA PREPARATION DE LA MASSE'
               CALL TUER( ':NOD' , M )
               CALL TUER( ':VAB' , M )
               RETURN
            ENDIF
C
CPS         NIVO  = 4
            IMPRS = IMPRE
C            IMPRE = MAX(ABS(IMPRE)-5,0)    OPTIM
            VTG   = 1.
C
C        SUR LA RAIDEUR (A)
            CALL CLIMPC(M,NIV,VTG, NFNDL1,NINDL1,NF0,NIMUA,NF0,NF0,NF0,
     +                  NIBDCL,NF0,NIMUA,NF0,NF0)
            VTG = 0.
            CALL CLATRI(M,NIV,VTG,NFNDL1,NINDL1,NF0,NIATRI,NF0,NF0,NF0,
     +                  NIBDCL,NF0,NIATRI,NF0,NF0)
CPS            IMUA  = M(ICMUA+14)
CPS            IAAA  = M(ICMUA+17)
C AJOUT PS
            CALL SDREST(M,'MUA ',NF0,NIMUA,NZMUA,19, NCMUA,ICMUA)
            IMPRE = IMPRS
            IMUA  = M(ICMUA+14)
            IAAA  = M(ICMUA+17)
            CALL SDREST(M,'ATRI',NF0,NIATRI,NZATRI,16,NCATRI,ICATRI)
C FIN AJOUT PS
         ENDIF
C
C        RENUMEROTATION DES DEGRES DE LIBERTE LIBRES NODLIB
C        NODLIB(I) = NUMERO DU DEGRE DE LIBERTE S'IL EST LIBRE
C                 -INDICE DANS LA LISTE DES DL BLOQUES S'IL EST BLOQUE
C        NTDLIB    = NOMBRE TOTAL DE DEGRES DE LIBERTE LIBRES
C        ---------------------------------------------------------------
C
         CALL REDLIB(M,LNOBL,M(IANOBL),NTDL,IADLIB,NTDLIB)
         IF (IMPRE.GE.4) WRITE (IMPRIM,170) NTDLIB
         M(M(ICVVPR+8)+1) = NTDLIB
C         NVALPR = NTDLIB     OPTIM
C
C        SUPPRESSION DES LIGNES ET COLONNES DES DL BLOQUES DES 2 MATRICE
C        ---------------------------------------------------------------
C
         IF (NTYT1.EQ.5) THEN
            CALL PCDLID(M,NTDL,M(IADLIB),NCODST,M(IMUA),M(IAAA))
            CALL PELCAD(M,NTDL,M(IADLIB),NCOL,M(M(ICATRI+14)))
         ELSE
            CALL PCDLIR(M,NTDL,M(IADLIB),NCODST,M(IMUA),M(IAAA))
            CALL PELCAR(M,NTDL,M(IADLIB),NCOL,M(M(ICATRI+14)))
         ENDIF
C
      ELSE
         NTDLIB = NTDL
         IMPRS = IMPRE
         ICBDCL = 0 
         NCLRL = 0 
      ENDIF
C        SAUVEGARDE DANS LE TABLEAU RAID (AU LIEU DU FICHIER NFMUA)
C        DE LA MATRICE DE MASSE INITIALE
C        ----------------------------------------------------------
C
      IARAID = 0
      LARAID = NBREMO * M( IMUA + NTDLIB )
      CALL READRE(NTYT1,':AID',IARAID,LARAID,M,NR)
C        IAA = IAAA     OPTIM
      CALL TRTATA( M(IAAA),M(IARAID),LARAID )
      IMPRE = IMPRS
C
      IAVAUX=0
      CALL READRE(NTYT,':VVAUX',IAVAUX,NTDL*NTDLIB*NBREMO,M,NSORT)
C
      IF (NTYT.EQ.2) THEN
C         IF(IMPRE.GE.1) SECON=DINFO('DELTA CPU')    OPTIM
         CALL QRMODR(M,M(M(ICMUA+14)),M(M(ICATRI+14)),M(IARAID),
     +               M(IAMATR),M(IAWW),M(M(ICVVPR+11)),M(M(ICVVPR+14)),
     +               NTDLIB,NIVO,ALPHA,NCVEPR,M(M(ICBDCL+11)),
     +               M(M(ICBDCL+14)),NFBDCL,NCL,NCLRL,NCL1,NTDL,IMPRE,
     +               NZBDCL,M(IAVAUX))
           IF(IMPRE.GE.1)THEN
              SECON=DINFO('DELTA CPU')
              WRITE(IMPRIM,200)   SECON
          ENDIF
       ELSE IF (NTYT.EQ.5) THEN
C         IF(IMPRE.GE.1) SECON=DINFO('DELTA CPU')    OPTIM
         CALL QRMODD(M,M(M(ICMUA+14)),M(M(ICATRI+14)),M(IARAID),
     +               M(IAMATR),M(IAWW),M(M(ICVVPR+11)),M(M(ICVVPR+14)),
     +               NTDLIB,NIVO,ALPHA,NCVEPR,M(M(ICBDCL+11)),
     +               M(M(ICBDCL+14)),NFBDCL,NCL,NCLRL,NCL1,NTDL,IMPRE,
     +               NZBDCL,M(IAVAUX))
             IF(IMPRE.GE.1)THEN
              SECON=DINFO('DELTA CPU')
              WRITE(IMPRIM,210)   SECON
          ENDIF
        ELSE
         STOP
      ENDIF
      CALL TUER(':MAT',M)
      CALL TUER(':WW ',M)
C
C     SAUVEGARDE DE LA S.D.S VVPR
C     ---------------------------
C
      M(ICVVPR+14) = IAVAUX
      NMEVVP = 0
      CALL SDSAUV(M,'VVPR',NFVVPR,NIVVPR,M(ICVVPR),16,NCVVPR,ICVVPR,
     +            NMEVVP)
      IF (NFVVPR.GT.0) THEN
         CALL ESVVPR(M,NFVVPR,NMEVVP,ICVVPR)
      ELSE
         WRITE (IMPRIM,150)
      ENDIF
      IF (IMPRE.NE.0) WRITE (IMPRIM,120)
      END

