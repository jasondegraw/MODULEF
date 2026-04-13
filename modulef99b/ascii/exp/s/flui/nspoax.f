      SUBROUTINE NSPOAX (M,XM,IT,NFMAIL,NFCOOR,NFTAE,NFMUA1,NFMUA2,
     +                   NFMUA3,NFMUA4,NFMUA5,NFB1,NFB2,NFB3,NFB4,
     +                   NFBDC1,NFBDC2,NFBDC3,NFBDC4)
C *****************************************************************
C
C     RESOLUTION DES EQUATIONS DE NAVIER - STOKES AXISYMETRIQUES
C     DANS LA FORMULATION PSI-OMEGA-C .
C     ELEMENTS TRIANGULAIRES P1 DROITS.
C
C     PARAMETRES:
C     ***********
C     CONVENTIONS: -FICHIER NON-MODIFIE TOUT AU LONG DES ITERATIONS: (=)
C                           MODIFIE AU COURS DES ITERATIONS:         (#)
C
C       M,XM:   SUPER-TABLEAU
C       IT:     A L'ENTREE : NO DE LA 1-ERE ITERATION A EFFECTUER
C               IT=-2 : PSI ET C DOIVENT ETRE FOURNIS PAR L'UTILISA-
C                         TEUR (SDB DE NIV. 2 ET 4)
C               IT=-1 : PSI DOIT ETRE FOURNI (SDB DE NIV. 2)
C               IT=0  : ON PART DE LA SOLUTION OMEGA=0 (PB DE STOKES)
C               IT>0  : PSI C ET OMEGA SONT DONNES PAR LE RESULTAT
C                       D'ITERATIONS PRECEDENTES
C               IT>=2 : IL Y A DEJA EU UN APPEL A NSPOAX DANS LE PROG.
C                       ET ON UTILISE LES MEMES FICHIERS AUXILIAIRES
C
C               A LA SORTIE : NO DE LA DERNIERE ITERATION
C
C       NFMAIL : (>0) FICHIER CONTENANT A L ENTREE LA SD MAIL-0 (=)
C       NFCOOR : (>0)             '           '          COOR-0 (=)
C       NFTAE  : (>0)         DE TRAVAIL
C       NFMUA1 : (<0)         CONTENANT A L ENTREE LA SD MUA-1
C                             (=) POUR IT>0
C                             (#) POUR IT<=0 ; CONTIENT A LA SORTIE
C                                 LA SDMUA-1 .
C       NFMUA2 : (<0)         CONTIENT A LA SORTIE LA SD MUA-2
C                             (#) POUR IT<=0 ; CONTIENT A L ENTREE
C                             LA SDMUA-2 (=) POUR IT>0.
C       NFMUA3 : (<0)         CONTIENT LA SDMUA-7 (=) .
C       NFMUA4 : (<0)         DE TRAVAIL
C       NFMUA5 : (<0)         DE TRAVAIL
C       NFB1   : (<0)         CONTENANT A L ENTREE LA SD B-2 SI IT#0
C                                         LA SORTIE LA SD B-2    (#)
C       NFB2   : (<0)         CONTENANT A L ENTREE LA SD B-4 SI IT#-1,0
C                                         LA SORTIE LA SD B-4    (#)
C       NFB3   : (<0)         CONTENANT A L ENTREE LA SD B-6 SI IT>0
C                                         LA SORTIE LA SD B-6    (#)
C       NFB4   : (<0)         DE TRAVAIL
C       NFBDC1 : (>0)         CONTENANT A L ENTREE LA SD BDCL-1 (=)
C       NFBDC2 : (>0)         CONTENANT A L ENTREE LA SD BDCL-3 (=)
C       NFBDC3 : (>0)         CONTENANT A L ENTREE LA SD BDCL-5 SI IT#0
C                                         LA SORTIE LA SDBDCL-5  (#)
C       NFBDC4 : (>0)         CONTENANT A L ENTREE LA SD BDCL-2
C                             DONNANT DPSI/DN SUR LA FRONTIERE (#),IT<=0
C     RESTRICTIONS :    TOUS LES FICHIERS D'ACCES DIRECT DOIVENT
C     --------------    AVOIR LA MEME LONGUEUR DE PAGES ET LE MEME
C                       NB DE PAGES
C
C ********************************************************************
C     PH. CAUSSIGNAC , EPFL , AOUT 81 .
C ....................................................................
C
      DIMENSION M(*),XM(*),A1(1),NZMUA(19),NZB(16)
      EQUIVALENCE (NZMUA(1),NEMUA),(NZB(1),NEB)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ XXX(29),IMPRE,XXXX(3)
      COMMON /XALER/ IV,NPSI,R0,NOE,NOEB,XX(2),VTG,XTEST(3),EPS,MAXIT
      COMMON /ALBDCL/ NEBDCL(22)
      COMMON /ALMUA/ NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                     NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                     NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      COMMON /ALB/ NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +                 NB3,IAB3,LB3,NB4,IAB4,LB4
 1012 FORMAT(//,'  ERREUR DANS NSPOAX : IV=0 ET IT=-2 ',//)
 1000 FORMAT (////,55X,'ITERATION NO ',I5,//)
 1001 FORMAT(//,' VALEUR DE NRETOU POUR LE PB 1: =0: PAS DE PIVOT<EPS;',
     +          ' =1: SINON ----- =',I5,//)
 1002 FORMAT (//' VALEUR DE NRETOU POUR LE PB 2: =0: PAS DE PIVOT',
     +          ' =1: SINON ----- =',I5,//)
 1003 FORMAT (//' VALEUR DE NRETOU POUR LE PB 3: =0: PAS DE PIVOT',
     +  '<EPS   =1: SINON  ',I5//)
 2000 FORMAT(//,' VALEUR DE TEST POUR LE PROBLEME NO ',I2,'  :',
     +          E13.6,/)
 2001 FORMAT(//,1X,'NOEUD NO',9X,'VALEUR DE PSI',6X,
     +      'VALEUR DE C',5X,'VALEUR DE OMEGA',//)
 2002 FORMAT(3X,I6,4X,3(5X,E13.6),/)
C
      IF (IT.NE.-2.OR.IV.NE.0)  GO  TO  1
      WRITE (IMPRIM,1012)
      RETURN
    1 IMPR=IMPRE
      IMPRE=0
C
C     INITIALISATION DE NIT ET NOEB ET DES FICHIERS NFMUA4 ET NFB4
C
      NIT=1
      IF (IMPR.GT.0.AND.IT.LE.0)  WRITE (IMPRIM,1000) NIT
      CALL SDREST (M,'BDCL',NFBDC1,1,NEBDCL,22,NC,IAC)
      NOEB=M(NEBDCL(9)+5)
      CALL TUERSD (M,'BDCL',1,1)
      IF (IT.GE.2) GOTO 100
      CALL OUVDIR (-NFMUA3,NBPAGE,LPAGE,IPLEC,1,M)
      CALL DEFDIR (-NFMUA4,NBPAGE,LPAGE,M)
      CALL DEFDIR (-NFMUA5,NBPAGE,LPAGE,M)
      CALL DEFDIR (-NFB4,NBPAGE,LPAGE,M)
      IF (IT.GT.0)  GO  TO  100
C
C     CAS IT<=0 : CONSTRUIRE LES SD MUA-1,MUA-2,BDCL-5.
C     ***********  DEFINIR LES FICHIERS D'ACCES DIRECT .
C
C
C     CALCUL DES MATRICES ELEMENTAIRES POUR LE PROBLEME 1:
C     ***************************************************
C
      CALL TAEFLU (M,NFMAIL,0,NFCOOR,0,1,-999,A1,NFTAE,1)
C
C     SAUVETAGE DU TAB. B4 DE LA SDB-2 DS 4HBBBB SI IT<0
C     **************************************************
C
      IF (IT.LT.0)  CALL TAEFL4 (M,M,NFB1,2,IAB)
C
C     ASSEMBLAGE DE LA MATRICE DE RIGIDITE POUR LE PROBLEME 1:
C     ********************************************************
C
      CALL DEFDIR (-NFMUA2,NBPAGE,LPAGE,M)
C
      CALL ASMAPS (M,1,NFTAE,1,0,0,NFMUA1,1,NFMUA2,2)
C
      CALL TUERSD (M,'MUA ',1,1)
      CALL TUERSD (M,'MUA ',2,1)
      IF (IT.EQ.0)  CALL DEFDIR (-NFB1,NBPAGE,LPAGE,M)
      IF ((IT.EQ.0.OR.IT.EQ.-1).AND.IV.NE.0)
     +    CALL DEFDIR (-NFB2,NBPAGE,LPAGE,M)
      CALL DEFDIR (-NFB3,NBPAGE,LPAGE,M)
C
C     ASSEMBLAGE DU SECOND MEMBRE DU PROBLEME 1:
C     ******************************************
C
      CALL ASMBMS (M,2,1,-1,NFTAE,1,0,0,NFB1,2,0)
      CALL TUERSD (M,'TAE ',1,1)
C
C     CONDITIONS AUX LIMITES DU PROBLEME 1 :
C     **************************************
C
      CALL CLIMPS (M,2,VTG,0,0,NFMUA2,2,NFB1,2,NFBDC1,1,NFMUA1,1,
     +             NFB4,0)
C
      CALL TUERSD (M,'B   ',0,1)
      CALL TUERSD (M,'MUA ',2,1)
      CALL TUERSD (M,'BDCL',1,1)
C
C     PREPARATION DU CALCUL DES CONDITIONS DE BORD POUR LE PB 3:
C     **********************************************************
C
      CALL BORD1 (M,M,NFMUA1,NFBDC3,NFCOOR,NFMAIL)
C
      CALL TUERSD (M,'MUA ',1,1)
C
      CALL BORD2 (M,NFBDC3,NFB1)
      IF (IT.EQ.0)  GO  TO  10
C
C     RESTITUTION DU TABLEAU B4 DE LA SDB-2 SI IT<0
C     *********************************************
C
      CALL LEB4 (M,NFB1)
      CALL TRTATA (M(IAB),M(IAB4),NOE)
      CALL ECB4 (M,NFB1)
      CALL TUER ('BBBB',M)
C
   10 CALL TUERSD (M,'B   ',2,1)
C
C     FACTORISATION DE LA MATRICE DE RIGIDITE DU PB 1
C     ***********************************************
      CALL CHOLPS (M,1.E-13,1,0,0,NFMUA1,1,NFMUA1,1,NRETOU)
      CALL TUERSD (M,'MUA ',1,1)
      IF (IMPR.GT.5)  WRITE (IMPRIM,1001) NRETOU
C
      IT1=1-IT
      GO  TO (110,200,200) , IT1
C     ***********************************
C     *                                 *
C     *         PROBLEME 1              *
C     *                                 *
C     ***********************************
C
C
C     CALCUL DU SECOND MEMBRE DU PROBLEME 1:
C     **************************************
  100 IF (IMPR.GT.0)  WRITE (IMPRIM,1000) NIT
C
      CALL TAEFLU (M,NFMAIL,0,NFCOOR,0,4,NFB3,A1,NFTAE,1)
C
C     SAUVETAGE DS LE TAB. 4HBBBB DU TAB. B4 DE LA SDB-2
C     **************************************************
C
      CALL TAEFL4 (M,M,NFB1,2,IAB)
C
C
C     ASSEMBLAGE DU SECOND MEMBRE DU PROBLEME 1:
C     ******************************************
C
      CALL ASMBMS (M,2,1,-1,NFTAE,1,0,0,NFB1,2,0)
C
      CALL TUERSD (M,'TAE ',1,1)
C
C     CONDITIONS AUX LIMITES DU PROBLEME 1:
C     *************************************
C
      CALL CLIMPS (M,2,VTG,0,0,NFMUA2,2,NFB1,2,NFBDC1,1,NFMUA4,0,NFB4,0)
C
      CALL TUERSD (M,'MUA ',2,1)
      CALL TUERSD (M,'BDCL',1,1)
      CALL TUERSD (M,'MUA ',0,1)
      CALL TUERSD (M,'B   ',0,1)
C
C     PREPARATION DU CALCUL DES CONDITIONS DE BORD POUR LE PROBLEME 3:
C     ****************************************************************
C
      CALL BORD2 (M,NFBDC3,NFB1)
C
      CALL TUERSD (M,'B   ',2,1)
C
C     RESOLUTION DU SYSTEME LINEAIRE DU PROBLEME 1:
C     *********************************************
C
  110 CALL DRCHPS (M,2,0,0,0,NFMUA1,1,NFB4,0,0,0,NFB1,2)
C
      CALL TUERSD (M,'MUA ',1,1)
      CALL TUERSD (M,'B   ',0,1)
C
      IF (IT.GT.0.OR.NIT.GT.1)  CALL CALTES (M,M,1,NFB1,M(IAB))
      CALL TUER ('BBBB',M)
C
      CALL TABPSI (M,NFB1,IAAAA)
C
C
C     ***********************************
C     *                                 *
C     *         PROBLEME 2              *
C     *                                 *
C     ***********************************
C
C
C
C     INITIALISATION DU TAB. 4HAAAA SI NIT=1 ET IT=-1
C
  200 IF (NIT.GT.1.OR.IT.NE.-1)  GO  TO  201
      CALL TABPSI (M,NFB1,IAAAA)
C
C     CALCUL DES MATRICES ELEMENTAIRES DU PROBLEME 2:
C     ***********************************************
C     (RIGIDITE: CALCUL PARTIEL; SECOND MEMBRE: CALCUL COMPLET )
C
  201 CALL TAEFLU (M,NFMAIL,0,NFCOOR,0,2,0,M(IAAAA),NFTAE,3)
      IF (IV.EQ.0)  GO TO 202
C
C     SAUVETAGE DU TAB. B4 DE LA SDB-4 DS 4HBBBB SI IT>0 OU NIT>1.
C     ************************************************************
C
      IF(NIT.GT.1.OR.IT.GT.0)  CALL TAEFL4(M,M,NFB2,4,IAB)
C
C     ASSEMBLAGE DE LA MAT. DE RIGIDITE PARTIELLE POUR LE PROBLEME 2:
C     ***************************************************************
      CALL OUVDIR (-NFB2,NBPAGE,LPAGE,IPLEC,0,M)
  202 CALL OUVDIR (-NFMUA2,NBPAGE,LPAGE,IPLEC,0,M)
      CALL OUVDIR (-NFMUA4,NBPAGE,LPAGE,IPLEC,0,M)
C
      CALL SDREST (M,'MUA ',NFMUA3,7,NZMUA,19,NMUA,IAMUA)
      M(IAMUA2+1)=1
      M(IAMUA2+2)=NOE
      M(IAMUA2+3)=M(IAMUA4+NOE)
      M(IAMUA3+1)=NOE
      LMUA3=2
C
      CALL ASSMUA (M,1,NFTAE,3,0,0,0,7,0,4)
C
      CALL SDREST (M,'MUA ',NFMUA3,7,NZMUA,19,NMUA,IAMUA)
      CALL TROUVE (NTY,'MU4%',IMU4,LMU,NUMC,M)
      LMU42=M(IMU4+9)
      IAMU42=M(IMU4+8)
      DO 232 I=1,LMU42
  232 M(IAMU42+I-1)=M(IAMUA2+I-1)
      M(IAMU42+11)=1
      IAA=0
      CALL READRE (1,'MU43',IAA,LMUA3,M,NSORTI)
      M(IMU4+11)=IAA
      M(IMU4+12)=LMUA3
      LMU43=M(IMU4+12)
      IAMU43=M(IMU4+11)
      DO 233 I=1,LMU43
  233 M(IAMU43+I-1)=M(IAMUA3+I-1)
      CALL INICSD (M,'MUA ',4,NZMUA,19,NMU4,IMU4)
      CALL SDSAUV (M,'MUA ',NFMUA4,4,NZMUA,19,NMU4,IMU4,
     +             NMOSDS)
      CALL ECMUA5 (M,NFMUA4)
      CALL TUERSD (M,'MUA ',7,1)
      CALL TUERSD (M,'MUA ',4,1)
C
C     CALCUL COMPLET DE LA MATRICE DE RIGIDITE DU PROBLEME 2:
C     *******************************************************
C
      CALL COLMUA (M,M,NFMUA2,2,NFMUA4,4)
C
      IF (IV.EQ.0)  GO  TO  234
      IF (IT.NE.-2.OR.NIT.NE.1)  GO  TO  250
  234 CALL TUERSD (M,'TAE ',3,1)
      GO  TO 300
C
C     ASSEMBLAGE DU SECOND MEMBRE DU PROBLEME 2:
C     ******************************************
C
  250 CALL ASMBMS (M,2,1,-1,NFTAE,3,0,0,NFB2,4,0)
C
      CALL TUERSD (M,'TAE ',3,1)
C
C     CONDITIONS AUX LIMITES DU PROBLEME 2:
C     *************************************
      CALL CLIMPS(M,2,VTG,0,0,NFMUA4,4,NFB2,4,NFBDC2,3,NFMUA5,3,NFB2,4)
C
      CALL TUERSD (M,'MUA ',4,1)
      CALL TUERSD (M,'B   ',4,1)
      CALL TUERSD (M,'BDCL',3,1)
C
C     RESOLUTION DU SYSTEME LINEAIRE DU PROBLEME 2:
C     *********************************************
      CALL SDREST (M,'MUA ',NFMUA5,3,NZMUA,19,NALMUA,IALMUA)
      CALL LEMUA5 (M,NFMUA5)
      M(IAMUA2+1)=1
      M(IAMUA2+2)=NOE
      M(IAMUA2+3)=M(IAMUA4+NOE)
      M(IAMUA3+1)=NOE
      LMUA3=2
C
      CALL GAUSPC (M,1.E-13,1,0,0,0,3,0,3,NRETOU)
C
      IF (IMPR.GT.5)  WRITE (IMPRIM,1002) NRETOU
C
      CALL SDREST (M,'B   ',NFB2,4,NZB,16,NALB,IALB)
      CALL LEB4 (M,NFB2)
      M1=M(IAB2+3)
      M(IAB2+3)=NOE
      M2=M(IAB2+5)
      M(IAB2+5)=1
      M3=M(IAB3+1)
      M(IAB3+1)=NOE
      LB3=2
C
      CALL DRGAPC (M,2,0,0,0,0,3,0,4,0,0,0,4)
C
      CALL TUERSD (M,'MUA ',3,1)
C
      M(IAB2+3)=M1
      M(IAB2+5)=M2
      M(IAB3+1)=M3
      CALL ECB4 (M,NFB2)
      IF (IT.GT.0.OR.NIT.GT.1)  CALL CALTES (M,M,2,0,M(IAB))
      CALL TUER ('BBBB',M)
      CALL TUERSD (M,'B   ',4,1)
C
C     ***********************************
C     *                                 *
C     *         PROBLEME 3              *
C     *                                 *
C     ***********************************
C
C
C     INITIALISATION DE 4HAAAA SI IT=-2 ET NIT=1 OU IV=0
C
  300 IF (NIT.GT.1.OR.IV.GT.0.OR.IT.GT.-2)  GO  TO  301
      CALL TABPSI (M,NFB1,IAAAA)
C
C     CALCUL DES CONDITIONS DE BORD POUR LE PROBLEME 3:
C     *************************************************
C
C
  301 CALL BORD3 (M,NFBDC3,NFBDC4,NFB1)
C
      CALL TUERSD (M,'B   ',2,1)
C
C     CALCUL DES MATRICES ELEMENTAIRES DU PROBLEME 3:
C     ***********************************************
C     (RIGIDITE: CALCUL PARTIEL; SECOND MEMBRE: CALCUL COMPLET)
C
      CALL TAEFLU (M,NFMAIL,0,NFCOOR,0,3,NFB2,M(IAAAA),NFTAE,5)
C
      CALL TUER ('AAAA',M)
C
C     SAUVETAGE DU TAB. B4 DE LA SDB-6 DS 4HBBBB SI IT>0 OU NIT>1.
C     ************************************************************
C
      IF (IT.GT.0.OR.NIT.GT.1)  CALL TAEFL4 (M,M,NFB3,6,IAB)
C
C     ASSEMBLAGE DE LA MAT. DE RIGIDITE PARTIELLE POUR LE PROBLEME 3:
C     ***************************************************************
C
      CALL SDREST (M,'MUA ',NFMUA3,7,NZMUA,19,NMUA,IAMUA)
      M(IAMUA2+1)=1
      M(IAMUA2+2)=NOE
      M(IAMUA2+3)=M(IAMUA4+NOE)
      M(IAMUA3+1)=NOE
      LMUA3=2
C
      CALL ASSMUA (M,1,NFTAE,5,0,0,0,7,0,6)
C
      CALL SDREST (M,'MUA ',NFMUA3,7,NZMUA,19,NMUA,IAMUA)
      CALL TROUVE (NTY,'MU6%',IMU6,LMU,NUMC,M)
      LMU62=M(IMU6+9)
      IAMU62=M(IMU6+8)
      DO 342 I=1,LMU62
  342 M(IAMU62+I-1)=M(IAMUA2+I-1)
      M(IAMU62+11)=1
      IAA=0
      CALL READRE (1,'MU63',IAA,LMUA3,M,NSORTI)
      M(IMU6+11)=IAA
      M(IMU6+12)=LMUA3
      LMU63=M(IMU6+12)
      IAMU63=M(IMU6+11)
      DO 343 I=1,LMU63
  343 M(IAMU63+I-1)=M(IAMUA3+I-1)
      CALL INICSD (M,'MUA ',6,NZMUA,19,NMU6,IMU6)
      CALL SDSAUV (M,'MUA ',NFMUA5,6,NZMUA,19,NMU6,IMU6,
     +             NMOSDS)
      CALL ECMUA5 (M,NFMUA5)
      CALL TUERSD (M,'MUA ',6,1)
      CALL TUERSD (M,'MUA ',7,1)
C
C     CALCUL COMPLET DE LA MATRICE DE RIGIDITE DU PROBLEME 3:
C     *******************************************************
C
      CALL COLMUA (M,M,NFMUA4,4,NFMUA5,6)
C
C     ASSEMBLAGE DU SECOND MEMBRE DU PROBLEME 3:
C     ******************************************
C
      CALL ASMBMS (M,2,1,-1,NFTAE,5,0,0,NFB3,6,0)
C
      CALL TUERSD (M,'TAE ',5,1)
C
C     CONDITIONS AUX LIMITES DU PROBLEME 3:
C     *************************************
C
      CALL CLIMPS (M,2,VTG,0,0,NFMUA5,6,NFB3,6,NFBDC3,5,NFMUA5,6,NFB3,6)
C
      CALL TUERSD (M,'B   ',6,1)
      CALL TUERSD (M,'BDCL',5,1)
C
C     RESOLUTION DU SYSTEME LINEAIRE DU PROBLEME 3:
C     *********************************************
      CALL SDREST (M,'MUA ',NFMUA5,6,NZMUA,19,NALMUA,IALMUA)
      CALL LEMUA5 (M,NFMUA5)
      M(IAMUA2+1)=1
      M(IAMUA2+2)=NOE
      M(IAMUA2+3)=M(IAMUA4+NOE)
      M(IAMUA3+1)=NOE
      LMUA3=2
C
      CALL GAUSPC (M,1.E-13,1,0,0,0,6,0,6,NRETOU)
C
      IF (IMPR.GT.5)  WRITE (IMPRIM,1003) NRETOU
C
      CALL SDREST (M,'B   ',NFB3,6,NZB,16,NALB,IALB)
      CALL LEB4 (M,NFB3)
      M1=M(IAB2+3)
      M(IAB2+3)=NOE
      M2=M(IAB2+5)
      M(IAB2+5)=1
      M3=M(IAB3+1)
      M(IAB3+1)=NOE
      LB3=2
C
      CALL DRGAPC (M,2,0,0,0,0,6,0,6,0,0,0,6)
C
      CALL TUERSD (M,'MUA ',6,1)
C
      M(IAB2+3)=M1
      M(IAB2+5)=M2
      M(IAB3+1)=M3
      CALL ECB4 (M,NFB3)
C
      IF (IT.GT.0.OR.NIT.GT.1)  CALL CALTES (M,M,3,0,M(IAB))
      CALL TUERSD (M,'B   ',6,1)
      CALL TUER ('BBBB',M)
C
C     FIN DE L'ITERATION NIT
C     **********************
C
C     TEST D'ARRET ET IMPRESSION DES RESULTATS
C
      NIT=NIT+1
C
C     INITIALISATION DE XTEST(3) ET DE 4HBBB SI IV=0 ET NIT=2
C
      IF (IV.GT.0.OR.NIT.GT.2)  GO  TO  403
      XTEST(2)=0.
      IABBB=0
      CALL READRE (2,'BBB ',IABBB,NOE,M,NS)
      DO 404 I=1,NOE
  404 XM(IABBB+I-1)=0.
  403 IF (IT.LE.0.AND.NIT.EQ.2)  GO  TO  410
      TEST=AMAX1(XTEST(1),XTEST(2),XTEST(3))
      IF ( NIT.GT.MAXIT .OR. TEST.LE.EPS )  GO  TO  400
      IF (IMPR.EQ.0)  GO  TO  100
      DO 401 I=1,3
  401 WRITE (IMPRIM,2000) I,XTEST(I)
  410 IF (IMPR.LT.5)  GO  TO  100
      WRITE (IMPRIM,2001)
      CALL TAEFL4 (M,M,NFB1,2,IAB)
      IABB=0
      CALL READRE (2,'BB  ',IABB,NOE,M,NS)
      CALL TRTATA (M(IAB),M(IABB),NOE)
      IF (IV.EQ.0)  GO  TO  411
      CALL TAEFL4 (M,M,NFB2,4,IAB)
      IABBB=0
      CALL READRE (2,'BBB ',IABBB,NOE,M,NS)
      CALL TRTATA (M(IAB),M(IABBB),NOE)
  411 CALL TAEFL4 (M,M,NFB3,6,IAB)
      DO 412 I=1,NOE
  412 WRITE (IMPRIM,2002) I,XM(IABB+I-1),XM(IABBB+I-1),XM(IAB+I-1)
      CALL TUER ('BBBB',M)
      CALL TUER ('BB  ',M)
      IF (IV.NE.0)  CALL TUER ('BBB ',M)
      GO  TO  100
  400 DO 402 I=1,3
  402 WRITE (IMPRIM,2000) I,XTEST(I)
      IT=NIT-1+MAX0(0,IT)
      IF (IMPR.EQ.0)  GO  TO  420
      WRITE (IMPRIM,2001)
      CALL TAEFL4 (M,M,NFB1,2,IAB)
      IABB=0
      CALL READRE (2,'BB  ',IABB,NOE,M,NS)
      CALL TRTATA (M(IAB),M(IABB),NOE)
      IF (IV.EQ.0)  GO  TO  421
      CALL TAEFL4 (M,M,NFB2,4,IAB)
      IABBB=0
      CALL READRE (2,'BBB ',IABBB,NOE,M,NS)
      CALL TRTATA (M(IAB),M(IABBB),NOE)
  421 CALL TAEFL4 (M,M,NFB3,6,IAB)
      DO 422 I=1,NOE
  422 WRITE (IMPRIM,2002) I,XM(IABB+I-1),XM(IABBB+I-1),XM(IAB+I-1)
      CALL TUER ('BBBB',M)
      CALL TUER ('BB  ',M)
      CALL TUER ('BBB ',M)
  420 IMPRE=IMPR
      END
