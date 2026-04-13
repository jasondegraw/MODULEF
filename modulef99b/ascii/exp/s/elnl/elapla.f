      SUBROUTINE ELAPLA(M,XM,DM,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     &           NFBDCL,NIBDCL,NFMUA,NIMUA,NFBE,NIBE,NFNDL1,NINDL1,
     &           NFTAES,NITAES,NTTAES,NFBS,NIBS,NTTB,NOTEL,IOPLAS,
     &           TENSEL,DCPLAS,NALG,OMEGA,RO,PDLAM,NMAXIT,NFTAE,NITAE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MISE EN OUVRE DES ALGORITHMES ITERATIFS DE B. MERCIER
C  ---   ET A. BERMUDEZ-J.M. VIANO POUR LA RESOLUTION D UN
C        PROBLEME DE PLASTICITE PARFAITE TRIDIMENSIONNEL ( TETR 3P1D )
C        OU BIDIMENSIONNEL ( TRIA 2P1D , QUAD2Q1D) .
C        CRITERES DE PLASTICITE :  VON-MISES  OU  DRUCKER-PRAGER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C   M,XM,DM        : SUPER TABLEAU DE TRAVAIL
C   NF(NI)MAIL,COOR BDCL MUA...     : SUPPORT ET NIVEAU DES SDE. MAIL...
C                        MUA        : MATRICE FACTORISE APRES PRISE EN
C                                     COMPTE DES CONDITIONS AUX LIMITES
C                        BE         : SECONDS MEMBRES FIXES
C   NFTAES,NITAES  : SUPPORT ET NIVEAU DE LA SDS TAE DES CONTRAINTES
C   NOTEL          : OPTION DE L APPROCHE BIDIMENSIONNELLE
C                   > 0 : ISOTROPE ( 1 CONTRAINTES , 2 DEFORMATIONS PLAN
C                   < 0 : ANISOTROPE
C   IOPLAS         : OPTION DU CRITERE DE PLASTICITE
C                     1 : VON-MISES
C                     2 : DRUCKER-PRAGER
C   TENSEL         : TENSEUR D ELASTICITE
C   DCPLAS(*)      : CONSTANTES DEFINISSANT LE CRITERE DE PLASTICITE
C   NALG           : ALGORITME DEMANDE
C                     1 : A. BERMUDEZ-J.M. VIANO
C                     2 : B. MERCIER
C   OMEGA,RO       : PARAMETRES POUR NALG = 1
C   PDLAM          : PARAMETRE  POUR NALG = 2
C   NMAXIT         : NOMBRE MAXIMUN D ITERATIONS A EFECTUER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : VIANO REY,JUAN MANUEL . UNIVERSITE DE SANTIAGO DE
C  -----------   COMPOSTELA . ESPAGNE MARS 1982
C *************  VERSION MODIFIEE EN SEPT 1988 PAR PIERROT CEBTP
C *************  POUR TENIR COMPTE DE CONSTANTES DE PLASTIFICATION
C *************  VARIABLES SUIVANT  LES SOUS DOMAINES
C  ...................................................................
      CHARACTER*4 CHAR4
      DOUBLE PRECISION DVAR
      DOUBLE PRECISION DM,OMEGA,RO,PDLAM,DCPLAS,
     &                 AZZ1D,AZZ2D,ALFA1D,ALFA2D,E1,E2,ERR,TENSEL,
     &                 SGM(8),SIGME(3)
      DIMENSION DM(*),XM(*),M(*),ALFA1D(1,1),ALFA2D(1,1),
     &          AZZ1D(1,1),AZZ2D(1,1),TENSEL(*),DCPLAS(*),KTAE6(10),
     &          NONO(20),NOPOI(20),NREF(26),COORP(60)
      DIMENSION NZMAIL(67),NZCOOR(16),NZB(16),NZBDCL(22),
     &          NZMUA(19),NZTAE(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IFIL(3)
      COMMON/ALMAIL/NEMAIL,
     &     NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     &     NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     &     NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     &     NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     &     NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     &     NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     &     NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     &     NMAIL,IAMAIL,LMAIL
      COMMON/ALCOOR/NECOOR,NCOO0,IACOO0,LCOO0,   NCOO1,IACOO1,LCOO1,
     &                     NCOO2,IACOO2,LCOO2,   NCOO3,IACOO3,LCOO3,
     &                     NCOO4,IACOO4,LCOO4
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     &               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALBDCL/NEBDCL,NBCL0,IABCL0,LBCL0,   NBCL1,IABCL1,LBCL1,
     &                     NBCL2,IABCL2,LBCL2,   NBCL3,IABCL3,LBCL3,
     &                     NBCL4,IABCL4,LBCL4,   NBCL5,IABCL5,LBCL5,
     &                     NBCL6,IABCL6,LBCL6
      COMMON/ALMUA/NEMUA,  NMUA0,IAMUA0,LMUA0,   NMUA1,IAMUA1,LMUA1,
     &                     NMUA2,IAMUA2,LMUA2,   NMUA3,IAMUA3,LMAU3,
     &                     NMUA4,IAMUA4,LMUA4,   NMUA5,IAMUA5,LMUA5
      COMMON/ALTAE/NETAE,  NTAE0,IATAE0,LTAE0,   NTAE1,IATAE1,LTAE1,
     &                     NTAE2,IATAE2,LTAE2,   NTAE3,IATAE3,LTAE3,
     &                     NTAE4,IATAE4,LTAE4,   NTAE5,IATAE5,LTAE5,
     &                     NTAE6,IATAE6,LTAE6
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      EQUIVALENCE (NEMAIL,NZMAIL(1)),(NECOOR,NZCOOR(1)),
     &            (NEB,NZB(1)),(NEBDCL,NZBDCL(1)),(NEMUA,NZMUA(1)),
     &            (NETAE,NZTAE(1))
 1001 FORMAT(1X,78('&')/' MODULE ELAPLA : ',20A4/1X,78('&')/)
 1002 FORMAT(' ALGORITHME DEMANDE ( BERMUDEZ-VIANO : 1 , MERCIER : 2 )'
     &      ,' : ',I3)
 1003 FORMAT('   OMEGA : ',D13.5,' RO    : ',D13.5,' LAMBDA : ',D13.5/)
 1004 FORMAT(' S.D.E. MAIL   (NFMAIL ET NIMAIL) : ',2I6/
     &       ' S.D.E. COOR   (NFCOOR ET NICOOR) : ',2I6/
     &       ' S.D.E. BDCL   (NFBDCL ET NIBDCL) : ',2I6/
     &       ' S.D.E. MUA    (NFMUA  ET NIMUA ) : ',2I6/
     &       ' S.D.E. B      (NFB    ET NIB   ) : ',2I6/
     &       ' S.D.E. NDL1   (NFNDL1 ET NINDL1) : ',2I6/
     &       ' S.D.E. TAE    (NFTAE  ET NITAE ) : ',2I6/
     &       ' S.D.S. TAE    (NFTAES ET NITAES) : ',2I6/
     &       ' CRITERE DE PLASTICITE   (IOPLAS) : ',I6/
     &       ' OPTION DE CALCUL         (NOTEL) : ',I6)
 1008 FORMAT(' ** ITERATION NUMERO : ',I6,
     &       ' ERREUR RELATIVE GLOBALE : ',D15.7)
 1051 FORMAT(' %% ERREUR ELAPLA : S.D. B DE TYPE : ',I2,' AU LIEU DE 5')
 1052 FORMAT(' %% ERREUR ELAPLA : MATRICE DE CODE DE STOCKAGE : ',I6)
 1053 FORMAT(/1X,12('+')/' TRAITEMENT DU CAS DE CHARGE NUMERO :',I5
     &      /1X,12('+')/)
 1054 FORMAT(' %% ERREUR ELAPLA :  ND : ',I5,' AU LIEU D ETRE : ',I5)
 1055 FORMAT(30X,18('*')/30X,'* INITIALISATION *'/30X,18('*')/)
 1066 FORMAT(' ** WARNING ELAPLA : LES SOUS-PROGRAMMES POUR LE CAS'/,
     &'TRIDIMENSIONNEL NE SONT PAS ENCORE FINIS')
 1067 FORMAT(1X,78('&')/' FIN DU MODULE ELAPLA '/1X,78('&'))
 1070 FORMAT('    ***** SEUL LE CAS BIDIM ISOTROPE EST OPERATIONNEL')
  202 FORMAT(' %% ERREUR ELAPLA : NALG DOIT ETRE INFERIEUR OU EGAL A 4')
 2000 FORMAT(6(D14.6))
  103 FORMAT(/1X,' %% ERREUR ELAPLA : NUMERO DU TABLEAU DES ', 
     &  ' CONTRAINTES: ', I6, ' NOMBRE DE TABLEAUX ASSOCIES: ', I6/)
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1001) NTITRE
      IF ( NALG .GT. 4 ) THEN
         WRITE (IMPRIM,202)
         STOP
      END IF
      IF ( NALG .LT. 3 ) THEN
         OMEGA = .8
         RO    = .8
         PDLAM = 1.75
      ELSE
         NALG = NALG - 2
      END IF
      IF ( IMPRE .GT. 2 ) THEN
         WRITE (IMPRIM,1002) NALG
         WRITE (IMPRIM,1003) OMEGA,RO,PDLAM
         WRITE (IMPRIM,1004) NFMAIL,NIMAIL,NFCOOR,NICOOR,NFBDCL,NIBDCL,
     &                       NFMUA,NIMUA,NFBE,NIBE,NFNDL1,NINDL1,
     &                       NFTAE,NITAE,NFTAES,NITAES,IOPLAS,NOTEL
      END IF
C
C   DONNEES POUR LES ITERATIONS
C   ---------------------------
      IMPRC = MAX(0,IMPRE-5)
      IF(NALG.EQ.2) OMEGA=0.D+00
      IF(NALG.EQ.1) ALFA1D(1,1)=1./OMEGA
      IF(NALG.EQ.2) ALFA1D(1,1)=PDLAM
      ALFA2D(1,1) = - ALFA1D(1,1)
      AZZ1D(1,1)  = 1.D+00
      AZZ2D(1,1)  = 1.D+00
C
C   RESTAURATION DES S.D. D ENTREE
C   ------------------------------
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,NCMAIL,IACMAI)
      NTYELM = M(IAMAI2+2)
      NE     = M(IAMAI3)
      NOE    = M(IAMAI3+1)
      NDIM   = M(IAMAI2)
C      NCACAR = M(IAMAI2+6)
      NOPFI  = M(IAMAI2+11)
C      NCOPNP = M(IAMAI2+7)
C      NP     = M(IAMAI3+2)
C      NDSD   = M(IAMAI3+3)
C
C ON RESERVE UNE PLACE DANS M ( 'NUSD' ) POUR LES NUMEROS DE SOUS
C  DOMAINE PAR ELEMENT
C
      CALL READRE(1,'NUSD',IANUSD ,NE,M,NRET)
C
      CALL SDREST(M,'COOR',NFCOOR,NICOOR,NZCOOR,16,NCCOOR,IACCOO)
      IF(NFCOOR.GT.0) READ(NFCOOR) LE,(M(IACOO4+I-1),I=1,LE)
C
      CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCB1,ICB1)
      IF ( NFBE .GT. 0 ) READ(NFBE) LE,(M(IAB4-1+I),I=1,LE)
      NTYB  = M(IAB2)
      NDSM  = M(IAB2+2)
      ND    = M(IAB2+8)
      IF ( ND .NE. NDIM ) THEN
         WRITE (IMPRIM,1054) ND,NDIM
         STOP
      END IF
      IF ( NTYB .NE. 5 ) THEN
         WRITE (IMPRIM,1051) NTYB
         STOP
      END IF
C
      NOE1 = NOE+1
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,LE,KEE)
      NCLRL = M(IABCL2+2)
      NNNFI = M(IABCL2+3)
      NIVO  = 1
C
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      IF(NFMUA.GT.0) READ(NFMUA) LE,(M(IAMUA5-1+I),I=1,LE)
      NCODST = M(IAMUA2+5)
      NIVEAU = 2
      VTG    = 1.E+30
      IF ( NCODST .LT. 0 ) THEN
         WRITE (IMPRIM,1052) NCODST
         STOP
      END IF
C
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE)
      NTACE = M(IATAE2+2)
      NOT   = M(IATAE2+15)
      DO 201 J=1,NOT
         READ(NFTAE)
201   CONTINUE
      READ (NFTAE) LE,LE1,(M(IATAE6 + I -2),I=2,LE)
      NOPTIO = M(IATAE6 +9)
      NOT1   = NOT + 1
      DO 203 J=1,NOT1
         BACKSPACE NFTAE
203   CONTINUE
      IF ( NOT.GT.NTACE. OR. NOT.LT.1 ) THEN
         WRITE(IMPRIM,103) NOT,NTACE
      END IF
C
C  INITIALISATION DE LA S.D. TAE DE SORTIE
C  ---------------------------------------
      CALL INICSD(M,'TAE ',NITAES,NZTAE,22,NCTAE,IACTAE)
C  ------  TABLEAU TAE0  ------
      LTAE0 = MAX(32,LTAE0)
      CALL READRE(1,CHAR4(NTAE0),IATAE0,LTAE0,M,N)
      CALL INTAB0('TAE ',NITAES,0,M(IATAE0))
C  ------  TABLEAU TAE1  ------
      IF(NTTAES.GT.0) CALL COTASD(M,NTTAES,NTTAES,NTAE1,IATAE1,LTAE1)
C  ------  TABLEAU TAE2  ------
      LTAE2 = MAX(16,LTAE2)
      CALL READRE(1,CHAR4(NTAE2),IATAE2,LTAE2,M,N)
      IANDLN = 0
      CALL CNDLN(M,IANDLN,LNOET,NNOMAX,ND,NDLMAX,NZMAIL(2))
      M(IATAE2)   = NE
      M(IATAE2+1) = NOE
      M(IATAE2+2) = 1
      M(IATAE2+3) = NNOMAX
      M(IATAE2+4) = ND
      M(IATAE2+5) = NDLMAX
      M(IATAE2+6) = NTYELM
      M(IATAE2+7) = LNOET
      M(IATAE2+8) = 3
      M(IATAE2+9) = 0
      DO 111 IL=10,14
  111    M(IATAE2+IL) = 0
      M(IATAE2+15) = 1
C   ------  TABLEAU TAE3  ------
      L3    = NTYELM+LNOET
      LTAE3 = MAX(L3,LTAE3)
      CALL READRE(1,CHAR4(NTAE3),IATAE3,LTAE3,M,N)
      DO 416 JF=1,NTYELM
  416    M(IATAE3+JF-1)=M(IAMAID+JF-1)
      IVA = IATAE3+NTYELM
      DO 417 JG=1,LNOET
  417    M(IVA+JG-1)=M(IANDLN+JG-1)
C   ------  TABLEAU TAE4  ------
      LTAE4 = MAX(4,LTAE4)
      CALL READRE(1,CHAR4(NTAE4),IATAE4,LTAE4,M,N)
C
      CALL TYPMOT(NTYB,NBREMO)
      NDIM1 = NDIM-1
C      NDIM2 = NDIM+1
      NC    = 3*NDIM1
      NMAS2 = NC*NDSM*NBREMO
C
      LTAE6S= NMAS2 +11+NDIM
      M(IATAE4) = NMAS2  +11+NDIM
      M(IATAE4+1) = 5
      M(IATAE4+2) = 1
      M(IATAE4+3) = -1
C PAS D ADRESSAGE DU TABLEAU TAE5 : IL A TOUSJOURS 2 MOTS
      LTAE5 = MAX(2, LTAE5)
      CALL READRE(5,CHAR4(NTAE5),IATAE5,LTAE5,M,N)
C      LTAE6 = M(IATAE4)
      LTAE6 = MAX(LTAE6,LTAE6S)
      CALL READRE(5,CHAR4(NTAE6),IATAE6,LTAE6,M,N)
C
C     SAUVEGARDE
C     ----------
      CALL SDSAUV(M,'TAE ',NFTAES,NITAES,NZTAE,22,NCTAE,IACTAE,
     &                    NMETAE)
C
C     DESCRIPTEURS DU TABLEAU TAE6
C     ----------------------------
      ISIS2 = 10
      ISIS3 = ISIS2+NDIM
      NMAS1 = ISIS3+NMAS2
      KTAE6(1) = -1
      KTAE6(2) = ISIS2
      KTAE6(3) = ISIS3
      KTAE6(4) = 2
      KTAE6(5) = NDIM
      KTAE6(6) = 1
      KTAE6(7) = 5
      KTAE6(8) = NDSM
      KTAE6(9) = NC
      KTAE6(10)= 0
C
C    PREPARATION DE LA S.D. BS DE SORTIE
C    -----------------------------------
      IF(NTTB.EQ.1) THEN
       IF(NIBS.NE.NIBE) THEN
C     NON COPIE DES 5 PREMIERS TABLEAUX DU NIVEAU NIB DANS NIBS
C    ---------------------------------------------------------
      CALL COPISD(M,'B   ',5,NIBE,NCB1,ICB1,NIBS,NCBS,ICBS)
      CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
C      LB= NTDL*NDSM*NBREMO
C      CALL READRE(M(IAB2),CHAR4(NB4),IAB4,LB,M,I)
        ELSE
       NCBS = NCB1
       ICBS = ICB1
        END IF
      END IF
C
C    ADRESSAGE DES TABLEAUX AUXILIAIRES
C    ----------------------------------
      LVQ=NC*NE*NBREMO
      CALL READRE(5,'VQ  ',IAVQ ,LVQ,M,IRET)
      CALL READRE(5,'VQ1 ',IAVQ1,LVQ,M,IRET)
      LLBE  =  NTDL*NBREMO 
CCCCCCC      IABBB = IAB4
C     BUFFERISE IABBB
      CALL READRE(NTYB, 'BBB ', IABBB, LLBE*NDSM, M, IRET) 
           DO I=1,LLBE*NDSM
              M(IABBB+I-1) = M(IAB4+I-1)
           ENDDO
      CALL READRE(NTYB,'BEQN',IABEQN,LLBE,M,IRET)
      CALL READRE(NTYB,'BFIX',IABFIX,LLBE,M,IRET)
      CALL READRE(5,'CEL1',IACEL1,LVQ,M,IRET)
      LNELP = NE
      CALL READRE(1,'NELP',IANELP,LNELP,M,IRET)
C
      LDSIG = NC*NBREMO
      ICD1 = 6
      IF(NDIM.EQ.3) ICD1 = 21
      LCD1 = ICD1*NBREMO
      LCDSS = LCD1 + LDSIG
      CALL READRE(5,'CD1 ',IACD1,LCDSS,M,IRET)
      IADSIG = IACD1  + LCD1
C
      LCONT=LVQ*NDSM
      CALL READRE(5,'CONT',IACONT,LCONT,M,IRET)
C
      IF ( NALG .EQ. 1 ) THEN
         CALL READRE(5,'CEL2',IACEL2,LVQ,M,IRET)
      ELSE IF ( NALG .EQ. 2 ) THEN
         CALL READRE(NTYB,'CCC ',IACCC,LLBE,M,IRET)
      END IF
      NDSM3 = NDSM + 1
C
C   BOUCLE SUR LES CAS DE CHARGE
C   ----------------------------
      IAC1 = 1
      IAC2 = IAC1 + NDIM
      IAC3 = IAC2 + NDIM
      IAC4 = IAC3 + NDIM
C
      DO 80 ICAC=1,NDSM3
         IF(ICAC.EQ.NDSM3) GOTO 500
         IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1053) ICAC
C
         LLLVQ=LVQ/NBREMO
         DO 2 K=1,LLLVQ
            DM((IAVQ-1)/2+K)=0.D0
    2    CONTINUE
C
         DO 30 J=1,NTDL
            IZ=NDSM*(J-1)+ICAC
            DVAR =  DM((IAB4-1)/2+IZ)  
            DM((IABFIX-1)/2+J)=DM((IAB4-1)/2+IZ)
   30    CONTINUE
  500    CONTINUE 
C
C        BOUCLE DES ITERATIONS POUR CHAQUE CAS DE CHARGE
C        -----------------------------------------------
         DO 100 ITT=1,NMAXIT 
          IF(NOPTIO.NE.4.OR.ITT.LT.2) GO TO 1991
           JW  =0
1992       JW = JW +1
           DO 211 J =1,NOT1
           BACKSPACE NFTAE
211        CONTINUE
          IF(JW.LT.NE) GO TO 1992
1991            IF(ICAC.EQ.NDSM3) GOTO 25
            ITTT=ITT-1
C
            IABEQ1=(IABEQN-1)/2
            DO 4 K=1,NTDL
               DM(IABEQ1+K)=0.D0
    4       CONTINUE
C
            IF(ITT.EQ.1) GOTO 25
            KK1=IAVQ
            IAVQ=IAVQ1
            IAVQ1=KK1
            IF(ITT.LE.2.OR.NALG.EQ.2) GOTO 25
            KK2=IACEL1
            IACEL1=IACEL2
            IACEL2=KK2
   25       CONTINUE
C
C           BOUCLE SUR LES ELEMENTS
C           -----------------------
             IA=IAMAIL
C
             E1=0.D+00
             E2=0.D+00
             DO 14 I=1,NE
                IF(NOPFI.EQ.0) GO TO 5
                IA=IAMAIL
                READ(NFMAIL) LE,(M(IA+K-1),K=1,LE)
    5           CONTINUE
                CALL CLMAIL(M,M,IA,NTYE,NDSDE,NNO,NONO,NPO,NOPOI,COORP,
     &                      NREF,NCGE) 
                NNC = 4*NTYE -1
                NCOD1 = M(IAMAIB +NNC)
                KPLAS = 1 + IOPLAS*( NDSDE-1)
                 M(IANUSD+I-1)=NDSDE
C
                IF(ICAC.EQ.NDSM3) GOTO 59
C
                ITC=IAVQ+NBREMO*NC*(I-1)
                ITC1=IAVQ1+NBREMO*NC*(I-1)
                ITEL1=IACEL1+NBREMO*NC*(I-1)
                ITEL2=IACEL2+NBREMO*NC*(I-1)
C
                KIK=21*(NDSDE-1)
              IF( NOTEL . GT . 0) THEN
                DO 60 JI=1,2
   60           DM((IACD1-1)/2+JI)=TENSEL(KIK+JI)
                DO 61  JI = 3 , 6
   61           DM((IACD1-1)/2+JI)=0.D+00
             ELSE
                WRITE(IMPRIM,1070)
                STOP
             ENDIF
C
                IF(ITT.EQ.1) GOTO 101
                GOTO(222,333),NDIM1
C
C               CAS BIDIMENSIONNEL
C               ------------------
  222           CONTINUE
C
C               CALCUL DE CONTRAINTES ELASTIQUES
C               --------------------------------
C                CALL ELAPL1(NOTEL,M(IACD1),NOPOI,COORP(IAC1),
C    &               COORP(IAC2),COORP(IAC3),NTDL,M(IABBB),M(IADSIG))
C
                 CALL ELAPL1(NOTEL,NCOD1,M(IACD1),NOPOI,NPO,
     &              COORP,M(IABBB),M(IADSIG),NOT,M(IATAE6), 
CXXXX     &              COORP,M(IABFIX),M(IADSIG),NOT,M(IATAE6), 
     &             SGM,NFTAE,NOPTIO,NDSM,ICAC)
C
C              CALCUL DU VECTEUR Q SUIVANT ET DE LA SUITE DE CONVERGENCE
C              ---------------------------------------------------------
               GOTO(31,32),NALG
C
   32          CALL ELAPL2(M(IADSIG),M(ITC1),M(ITEL1),M(ITC),OMEGA,
     &                     RO,PDLAM,IOPLAS,DCPLAS(KPLAS),NOTEL,M(IACD1),
     &                     NALG)
               GOTO 33
C
  31           CALL ELAPL2(M(IADSIG),M(ITC1),M(ITC),M(ITEL1),OMEGA,
     &                     RO,PDLAM,IOPLAS,DCPLAS(KPLAS),NOTEL,M(IACD1),
     &                     NALG)
               GOTO 33
C
C              CAS TRIDIMENSIONNEL
C              -------------------
  333          CONTINUE
               WRITE (IMPRIM,1066)
               CALL ARRET(84)
CCC            CALL ELP3D1(NOTEL,M(IACD1),NOPOI,COORP(IAC1),
CCC  &              COORP(IAC2),COORP(IAC3),COORP(IAC4),NTDL,M(IABBB),
CCC  &              M(IADSIG))
               GOTO(55,56),NALG
   55          CALL ARRET(84)
CCC            CALL ELP3D2(M(IADSIG),M(ITC1),M(ITEL1),M(ITC),OMEGA,
CCC  &                     RO,PDLAM,IOPLAS,DCPLAS,NOTEL,M(IACD1),NALG)
               GOTO 33
   56          CALL ARRET(84)
CCC            CALL ELP3D2(M(IADSIG),M(ITC1),M(ITC),M(ITEL1),OMEGA,
CCC  &                     RO,PDLAM,IOPLAS,DCPLAS,NOTEL,M(IACD1),NALG)
   33          CONTINUE
C
C              CALCUL DE L'ERREUR RELATIVE
C              ---------------------------
               IF(ITT.LE.2) GOTO 101
               GOTO(38,39),NALG
   38          IITEL1=(ITEL1-1)/2
               IITEL2=(ITEL2-1)/2
               GOTO 34
   39          IITEL1=(ITC-1)/2
               IITEL2=(ITC1-1)/2
   34          CONTINUE
               DO 27 KK=1,NC
                  E1=E1+DABS(DM(IITEL1+KK)-DM(IITEL2+KK))
                  E2=E2+DABS(DM(IITEL2+KK))
   27          CONTINUE
  101          CONTINUE
               IF(NALG.EQ.2.AND.ITT.NE.1) ITC=ITEL1
               GOTO(57,58),NDIM1
C
C       CONTRIBUTION DE ELEMENT COURANT AU SECOND MEMBRE VARIABLE
C       ---------------------------------------------------------
   57          CALL ELAPL3(NOPOI,COORP(IAC1),COORP(IAC2),
     &              COORP(IAC3),COORP(IAC4),M(ITC),M(IABEQN),NPO,NOT,
     &              M(IATAE6),SGM,NFTAE,NOPTIO,ITT,ICAC)
               GOTO 59
   58          CALL ARRET(84)
CCC            CALL ELP3D3(NOPOI,COORP(IAC1),COORP(IAC2),
CCC  &              COORP(IAC3),COORP(IAC4),M(ITC),M(IABEQN))
   59          CONTINUE
C
C              ECRITURE DES TABLEAUX TAE5 ET TAE6
C              ----------------------------------
               IF(ICAC.NE.NDSM3) GOTO 406
               LE=2
               WRITE(NFTAES) LE,NDSDE,NMAS2
C
               LE=NMAS1+1
               IAECR = IACONT + NMAS2 * ( I - 1 ) - 1
               XGR = COORP(IAC1) + COORP(IAC2) + COORP(IAC3)
               YGR = COORP(IAC1+1) + COORP(IAC2+1) + COORP(IAC3+1)
               IF ( NDIM .EQ. 2 ) THEN
                 IF(NPO.EQ.4) THEN
                  XGR = (XGR +COORP(IAC4))/4.
                  YGR = (YGR +COORP(IAC4+1))/4. 
                 ELSE
                  XGR = XGR / 3.
                  YGR = YGR / 3.
                 END IF
                  WRITE(NFTAES) LE,NMAS1,(KTAE6(JP),JP=1,10),
     &                          XGR,YGR,(M(IAECR+JW),JW=1,NMAS2)
               ELSE IF ( NDIM .EQ. 3 ) THEN
                  XGR = ( XGR + COORP(IAC4) ) / 4.
                  YGR = ( YGR + COORP(IAC4+1) ) / 4.
                  ZGR = ( COORP(IAC1+2) + COORP(IAC2+2) + COORP(IAC3+2)
     &                + COORP(IAC4+2) ) / 4.
                  WRITE(NFTAES) LE,NMAS1,(KTAE6(JP),JP=1,10),
     &                          XGR,YGR,ZGR,(M(IAECR+JW),JW=1,NMAS2)
               END IF
  406          CONTINUE
   14       CONTINUE
            IF(ICAC.EQ.NDSM3) GOTO 410
C
C           L ERREUR EST PETITE?
C           -------------------
            IF(ITT.LE.2) GOTO 26
            ERR=E1/E2
            WRITE (IMPRIM,1008) ITTT,ERR
            IF(ERR.LE.1.D-03) GOTO 81
   26       CONTINUE
C
C  COMBINAISON LINEAIRE DES SECONDS MEMBRES
C  ----------------------------------------
            CALL SDB2MD(1,NTDL,NTDL,ALFA1D,1,0,M(IABFIX),
     &                  ALFA2D,  1 ,0,M(IABEQN),1,0,M(IABBB))
C
C  PRISE EN COMPTE DES CONDITIONS AUX LIMITES POUR LE S.M.
C  -------------------------------------------------------
            CALL CLBD1D(M,M,NFBDCL,M(IABCL2),M(IABCL3),M(IABCL4),M,DM,
     &                  M(IABBB),IMPRC,IABCL4,VTG,1,NIVO,NTDL,0,0)
C
            IF(NCLRL.EQ.0) GOTO 20
            CALL CLBRLD(M,M,M(IABCL2),M(IABCL5),M(IABCL6),IABCL6,NCLRL,
     &                  NFBDCL,NNNFI,1,NTDL,0,IMPRC,NIVO,0,VTG,M,DM,
     &                  M(IABBB),M,DM,M(IABBB),NMOTA)
C
   20       CONTINUE
C
C           RESOLUTION DU SYSTEME LINEAIRE
C           ------------------------------
            CALL DRCH1D(M(IAMUA4),M(IAMUA5),M(IABBB),NTDL,1,
     &                  NIVEAU,M(IABBB))
            IF(NCLRL) 22,22,21
   21       CALL RADLID(M,M,M,NFBDCL,NCLRL,1,M(IABBB),NZBDCL(2))
   22       CONTINUE
C
C           SI NALG=2 CALCUL DU VECTEUR INTERVENANT DANS
C           LE CALCUL DES CONTRAINTES ELASTIQUES
C           --------------------------------------------
            IF(NALG.NE.2) GOTO 100
            IF(ITT.EQ.1) GOTO 36
            CALL SDB2MD(1,NTDL,NTDL,AZZ1D,1,0,M(IABBB),
     &                  AZZ2D,1,0,M(IACCC),1,0,M(IABBB))
   36       CONTINUE
            DO 37 K=1,LLBE
               M(IACCC-1+K)=M(IABBB-1+K)
   37       CONTINUE
C
C           FIN DU BOUCLE DES ITERATIONS
C           ----------------------------
  100    CONTINUE
C
C        CALCUL DES ELEMENTS PLASTIQUES ET IMPRESSION DES RESULTATS
C        ----------------------------------------------------------
   81    CONTINUE
         GOTO(40,41),NALG
   40   CALL ELAPL4(M(IACEL1),NE,IOPLAS,DCPLAS,IMPRE,M(IANELP),
     &    M(IANUSD))
         IADEB = ( IACONT - 1 ) /2 + ICAC
         DO 401 LJK=1,NC
            IALZZ = IADEB + NDSM * ( LJK - 1 )
            DO 401 LKK=1,NE
               IALZ = IALZZ + NDSM*NC*(LKK-1)
               JK   = NC * ( LKK - 1 ) + LJK
               DM( IALZ ) = DM( (IACEL1-1)/2 + JK )
  401    CONTINUE
         GOTO 80
   41    CALL ELAPL4(M(IAVQ),NE,IOPLAS,DCPLAS,IMPRE,M(IANELP),
     &     M(IANUSD))
         IADEB = ( IACONT - 1 ) /2 + ICAC
         DO 402 LJK=1,NC
            IALZZ = IADEB + NDSM * ( LJK - 1 )
            DO 402 LKK=1,NE
               IALZ = IALZZ + NDSM*NC*(LKK-1)
               JK   = NC * ( LKK - 1 ) + LJK
               DM( IALZ ) = DM( (IAVQ-1)/2 + JK )
  402    CONTINUE
C
C        FIN DU BOUCLE SUR LES CAS DE CHARGE
C        -----------------------------------
   80 CONTINUE
  410 CONTINUE
C
      IF(NTTB.EQ.1) THEN
C        SAUVEGARE DE LA S.D.S B
C         -----------------------
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
       IF ( NFBS .GT. 0 ) THEN
           LE = NDSM*NTDL*NBREMO
           WRITE(NFBS) LE,(M(IABBB-1+I),I=1,LE)
         END IF
      END IF
C
      CALL TUER('VQ  ',M)
      CALL TUER('VQ1 ',M)
      CALL TUER('BBB ',M)
      CALL TUER('BEQN',M)
      CALL TUER('BFIX',M)
      CALL TUER('CEL1',M)
      CALL TUER('NELP',M)
      CALL TUER('CD1 ',M)
      CALL TUER('CONT',M)
      IF(NALG.EQ.1) CALL TUER('CEL2',M)
      IF(NALG.EQ.2) CALL TUER('CCC ',M)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1067)
      END
