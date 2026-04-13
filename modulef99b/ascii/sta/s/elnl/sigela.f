      SUBROUTINE SIGELA(M,XM,DM,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +IEBDCL,NFBDCL,NIBDCL,NFMUA,NIMUA,NFBE,NIBE,NFNDL1,NINDL1,
     +NFBS,NIBS,NTBS,NNRFSC,NORFSC,NARCO,OPTICO,OMEGA,NMAXIT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: MISE EN OEUVRE D'UN ALGORIHME ITERATIF DU A A.BERMUDEZ ET J.M.
C ---  VIANO POUR LA RESOLUTION DU PROBLEME DE CONTACT UNILATERAL SANS
C      FROTTEMENT EN ELASTICITE SOIT AVEC UN SOLIDE RIGIDE ( PROBLEME
C      DE SIGNORINI ) SOIT AVEC AUTRE SOLIDE DE REPONSE ELASTIQUE.
C      CAS BIDIMENSIONNEL  : ELEMENTS TRIA2P1D
C      CAS TRIDIMENSIONNEL : ELEMENTS TETR3P1D
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES:
C ----------
C   M,XM,DM              : SUPER TABLEAU DE TRAVAIL
C   NF(NI)MAIL,COOR,BDCL...  : SUPPORT ET NIVEAU DES SDE MAIL.....
C                    MUA     : AVANT CONDITIONS AUX LIMITES
C                    BE      : SECONDS MEMBRES FIXES
C   NFBS,NIBS            : SUPPORT ET NIVEAU DE LA S.D.S. B
C   NTBS                 : NOMBRE DE TABLEAUX ASSOCIEES A LA S.D.S. B
C   IEBDCL               : EXISTENCE(>0) OU NON (0) DE LA S.D.E. BDCL
C   NNRFSC               : NOMBRE DE NUMEROS DE REFERENCE DE LA
C                          FRONTIERE DE CONTACT.
C   NORFSC(*)            : TABLEAU DES NNRFSC NUMEROS DE REFERENCE
C                          DE LA FRONTIERE DE CONTACT AVEC L'OBSTACLE
C   NARCO                : PARAMETER MAJORANT LE NOMBRE DE FACES
C                          (ARETES) DE LA SURFACE DE CONTACT
C   OPTICO               : OPTION DE CONTACT
C                          = 0 CONTACT RIGIDE ( SIGNORINI )
C                          > 0   '     ELASTIQUE=CTE.RIGIDITE
C   OMEGA                : PARAMETRE DE L'ALGORITHME
C   NMAXIT               : NOMBRE MAXIMUN D ITERATIONS A EFECTUER
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.M. VIANO REY.SANTIAGO DE COMPOSTELA.1984
C ....................................................................
      CHARACTER*4 CHAR4
      CHARACTER*72 COMENT
      DOUBLE PRECISION DM,OMEGA,E,E1,OPTICO
      DIMENSION DM(*),XM(*),M(*)
      DIMENSION NZMAIL(67),NZCOOR(16),NZB(16),NZBDCL(22),NZMUA(19)
      DIMENSION NONO(20),NOPOI(20),COORP(60),NREF(26),NORFSC(NNRFSC)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),
     +       LONREE,IMPRE,IMPLEC,INILEC,IFILL
      COMMON/ALMAIL/NEMAIL,NMAI0,IAMAI0,LMAI0,   NMAI1,IAMAI1,LMAI1,
     +                     NMAI2,IAMAI2,LMAI2,   NMAI3,IAMAI3,LMAI3,
     +                     NMAI4,IAMAI4,LMAI4,   NMAI5,IAMAI5,LMAI5,
     +                     NMAI6,IAMAI6,LMAI6,   NMAI7,IAMAI7,LMAI7,
     +                     NMAI8,IAMAI8,LMAI8,   NMAI9,IAMAI9,LMAI9,
     +                     NMAIA,IAMAIA,LMAIA,   NMAIB,IAMAIB,LMAIB,
     +                     NMAIC,IAMAIC,LMAIC,   NMAID,IAMAID,LMAID,
     +                     NMAIE,IAMAIE,LMAIE,   NMAIF,IAMAIF,LMAIF,
     +                     NMAIG,IAMAIG,LMAIG,   NMAIH,IAMAIH,LMAIH,
     +                     NMAII,IAMAII,LMAII,   NMAIJ,IAMAIJ,LMAIJ,
     +                     NMAIK,IAMAIK,LMAIK,   NMAIL,IAMAIL,LMAIL
      COMMON/ALCOOR/NECOOR,NCOO0,IACOO0,LCOO0,   NCOO1,IACOO1,LCOO1,
     +                     NCOO2,IACOO2,LCOO2,   NCOO3,IACOO3,LCOO3,
     +                     NCOO4,IACOO4,LCOO4
      COMMON/ALB/NEB,      NB0  ,IAB0  ,LB0  ,   NB1  ,IAB1  ,LB1  ,
     +                     NB2  ,IAB2  ,LB2  ,   NB3  ,IAB3  ,LB3  ,
     +                     NB4  ,IAB4  ,LB4
      COMMON/ALBDCL/NEBDCL,NBCL0,IABCL0,LBCL0,   NBCL1,IABCL1,LBCL1,
     +                     NBCL2,IABCL2,LBCL2,   NBCL3,IABCL3,LBCL3,
     +                     NBCL4,IABCL4,LBCL4,   NBCL5,IABCL5,LBCL5,
     +                     NBCL6,IABCL6,LBCL6
      COMMON/ALMUA/NEMUA,  NMUA0,IAMUA0,LMUA0,   NMUA1,IAMUA1,LMUA1,
     +                     NMUA2,IAMUA2,LMUA2,   NMUA3,IAMUA3,LMUA3,
     +                     NMUA4,IAMUA4,LMUA4,   NMUA5,IAMUA5,LMUA5
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      EQUIVALENCE (NEMAIL,NZMAIL(1)),(NECOOR,NZCOOR(1)),
     +            (NEB,NZB(1)),(NEBDCL,NZBDCL(1)),(NEMUA,NZMUA(1))
 1001 FORMAT(1X,78('&')/,'  MODULE SIGELA :',20A4/,1X,78('&')/)
 1002 FORMAT(' S.D.E. MAIL    (NFMAIL ET NIMAIL)  : ',2I6/
     +       ' S.D.E. COOR    (NFCOOR ET NICOOR)  : ',2I6/
     +       ' S.D.E. BDCL    (NFBDCL ET NIBDCL)  : ',2I6/
     +       ' S.D.E. MUA     (NFMUA  ET NIMUA )  : ',2I6/
     +       ' S.D.E. B       (NFB    ET NIB   )  : ',2I6/
     +       ' S.D.E. NDL1    (NFNDL1 ET NINDL1)  : ',2I6/
     +       ' S.D.S. B       (NFBS   ET NIBS  )  : ',2I6/
     +       ' NBRE REFERENCES SURFACE DE CONTACT (NNRFSC): ',I6/
     +       ' NOMBRE ARETES (FACES) DE CONTACT   (NARCO ): ',I6/
     +       ' OPTION CONTACT                     (OPTICO): ',D13.5/
     +       ' PARAMETRE ALGORITHME BERMUDEZ-VIANO(OMEGA ): ',D13.5/
     +       ' DERNIERE ITERATION A EFECTUER      (NMAXIT): ',I6)
 1003 FORMAT(///,60('-'),/,' DESCRIPTION DES',I6,' FACES(ARETES) DE '
     +,' LA SURFACE  DE  CONTACT',/,60('-'),///)
 1004 FORMAT(60('-'),/,' FACE ( ARETE )  NREF   NUMERO DES NOEUDS  '
     +,/,60('-'))
 1005 FORMAT(3X,I6,3X,I6,3X,3I6)
 1006 FORMAT(60('-'),/,'   FACE (ARETE)',5X,'     VECTEUR      '
     +,'NORMAL',/,60('-'))
 1007 FORMAT(3X,I6,8X,3D15.8)
 1008 FORMAT(60('-'),/,'   FACE (ARETE)',5X,'DISTANCE NORMALISEE'
     +,' DES SOMMETS A LOBSTACLE',/,60('-'))
 1009 FORMAT(///,' CAS DE CHARGE:  ',I4,/,15('-')/)
 1015 FORMAT(//,60('-'),/,'     ITERATION            ',
     +'ERREUR RELATIVE GLOBALE',/,60('-'))
 1010 FORMAT(7X,I4,18X,D15.8)
 1011 FORMAT(1X,78('&')/,' FIN DU MODULE SIGELA '/,1X,78('&')/)
 1012 FORMAT(60('-')/)
 1013 FORMAT(1X,' %% WARNING SIGELA : DANS LA DIRECTION DE LA',
     +1X,'NORMAL',/,
     +1X,'ET EN PARTANT DU POINT',I6,'DE L''ARETE(FACE)',I6,/,
     +1X,'L''OBSTACLE EST TROP LOIN.LA DISTANCE EST MISE A :',D13.5/
     +1X,'ATTENTION A LA FONCTION FFRONT'/)
 1014 FORMAT(1X,' %% ERREUR SIGELA : NARCO =',I6,'EST PETIT'/
     +          '    RELANCEZ AVEC UNE VALEUR PLUS GRANDE  '/)
C
C
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1001) NTITRE
      IF ( IMPRE .GT. 3 ) THEN
      WRITE (IMPRIM,1002) NFMAIL,NIMAIL,NFCOOR,NICOOR,NFBDCL,NIBDCL,
     +NFMUA,NIMUA,NFBE,NIBE,NFNDL1,NINDL1,NFBS,NIBS,NNRFSC,NARCO,
     +OPTICO,OMEGA,NMAXIT
      END IF
C
C   RESTAURATION DES S.D. D'ENTREE
C   -------------------------------------------
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,
     +                   NCMAIL,IACMAI)
      NE     = M(IAMAI3)
      NOE    = M(IAMAI3+1)
      NDIM   = M(IAMAI2)
      CALL SDREST(M,'COOR',NFCOOR,NICOOR,NZCOOR,16,
     +                     NCCOOR,IACCOO)
      IF(NFCOOR.GT.0) READ(NFCOOR) LE,(M(IACOO4+I-1),I=1,LE)
C
      CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
      IF(NFBE.GT.0) READ(NFBE) LE,(M(IAB4-1+I),I=1,LE)
      NTYB=M(IAB2)
      NDSM=M(IAB2+2)
      ND  =M(IAB2+8)
      NTASB = M(IAB0+31)
      CALL TYPMOT(NTYB,NBREMO)
C
      NOE1=NOE+1
      NTDL=LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
      IF ( IEBDCL .NE. 0 ) THEN
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +                      NCBDCS,ICBDCS)
      NCART=M(IABCL2+1)
      NNNFI=M(IABCL2+3)
      END IF
C
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,
     +                    NCMUA,ICMUA)
      IF(NFMUA.GT.0) READ(NFMUA) LE,(M(IAMUA5-1+I),I=1,LE)
      NCODSA=M(IAMUA2+5)
      LBDPDL=M(IAMUA2+7)
C
C   INITIALISATION DE LA S.D. B DE SORTIE
C   -------------------------------------
      IABF  =IAB4
      IF(NIBE.NE.NIBS) THEN
      CALL COPISD(M,'B   ',4,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
      CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
      IF ( NTASB .NE. 0 ) THEN
         CALL TUER(CHAR4(NB1),M)
         IAB1 = 0
      END IF
      LB4   =NTDL*NDSM*NBREMO
      CALL READRE(NTYB,CHAR4(NB4),IAB4,LB4,M,NSORT)
      ELSE
      NCBS  =NCBE
      ICBS  =ICBE
      END IF
      NTASB = NTBS + 1
      M(IAB0+30) = M(IAB0+30) + 1
      M(IAB0+31) = NTASB
      CALL COTASD(M,NTBS,NTASB,NB1,IAB1,LB1)
C
C
C  RESTAURATION DES DONNEES CONCERNANT LA SURFACE DE CONTACT
C  ---------------------------------------------------------
      LSOCO = NDIM*NARCO
      ISOCO = 0
      CALL ADRESS(1,'SOCO',ISOCO,LSOCO,M)
C
      LCSCO = NDIM*LSOCO
      ICSCO = 0
      CALL ADRESS(2,'CSCO',ICSCO,LCSCO,M)
C
      LNRCO = NARCO
      INRCO = 0
      CALL ADRESS(1,'NRCO',INRCO,LNRCO,M)
C
      NDIM1  = NDIM + 1
      NFAC   = 0
C
C CONSTRUTION DU TABLEAU DE FACES DE CONTACT (N. REF.=NORFSC)
C -----------------------------------------------------------
      IA  = IAMAIL
      DO 18 I=1,NE
      CALL CLMAIL(M,M,IA,NTYE,NDSDE,NNO,NONO,NPO,NOPOI,
     +            COORP,NREF,NCGE)
      IAD = NBSOME(NCGE)
      IF ( NDIM .EQ. 3 ) IAD = IAD + NBARET(NCGE)
         DO 20 J = 1,NDIM1
            NFARJ=NREF(IAD + J)
            DO 37 JK = 1,NNRFSC
               IF ( NFARJ .EQ. NORFSC(JK) ) THEN
                  ITC  = ISOCO + NDIM*NFAC
                  ITS  = ICSCO + NDIM*NDIM*NFAC
                  ITN  = INRCO + NFAC
                  NFAC = NFAC + 1
C
                  IF ( NFAC .GE. NARCO ) THEN
                     WRITE(IMPRIM,1014) NARCO
                     STOP
                  END IF
C
                  CALL SIGEL1(J,NDIM,NOPOI,M(ITC))
                  M(ITN) = NFARJ
                  DO 21 K = 1,NDIM
                     NK = M(ITC+K-1)
                     IAC= IACOO4+NDIM*(NK-1)
                     DO 22 JJ = 1,NDIM
                        XM(ITS+JJ-1) = XM(IAC+JJ-1)
   22                CONTINUE
                     ITS= ITS+NDIM
   21             CONTINUE
               END IF
   37      CONTINUE
   20    CONTINUE
   18 CONTINUE
C
      LSOCO = NDIM*NFAC
      LCSCO = NDIM*LSOCO
      LNRCO = NFAC
      CALL READRE(1,'SOCO',ISOCO,LSOCO,M,NRETO)
      CALL READRE(2,'CSCO',ICSCO,LCSCO,M,NRETO)
      CALL READRE(1,'NRCO',INRCO,LNRCO,M,NRETO)
C
C  VECTEURS UNITAIRES NORMALES A LES FACES (ARETES) DE CONTACT
C  ET CALCUL DE LA DISTANCE DES SOMMETS A L'OBSTACLE DANS
C  LA DIRECTION DE LA NORMAL.
C ---------------------------------------------------------
      LVECN = NBREMO*NDIM*NFAC
      IVECN = 0
      CALL ADRESS(5,'VECN',IVECN,LVECN,M)
      ISURF = 0
      CALL ADRESS(5,'SUSI',ISURF,LVECN,M)
      DO 24 J=1,NFAC
         ITC = ICSCO + NDIM*NDIM*(J-1)
         ITN = INRCO + (J-1)
         ITVN= IVECN + NBREMO*NDIM*(J-1)
         CALL SIGEL2(NDIM,XM(ITC),M(ITVN))
         ILL = ISURF + NBREMO*NDIM*(J-1)
         ILL = (ILL - 1)/2
         DO 25 K = 1,NDIM
            ITS1 = ITC + NDIM*(K-1)
            CALL SIGEL6(M(ITS1),M(ITVN),M(ITN),JTEST,DM(ILL+K))
            IF ( JTEST .EQ. 0 ) THEN
               WRITE(IMPRIM,1013) K,J,DM(ILL+K)
            END IF
   25    CONTINUE
   24 CONTINUE
C
C  DESCRIPTION DES FACES(ARETES) DE CONTACT
C  ----------------------------------------
      IF(IMPRE.GT.4) THEN
      WRITE(IMPRIM,1003) NFAC
      WRITE(IMPRIM,1004)
      IF (IMPRE .LE. 7) NFD = MIN(10,NFAC)
      IF (IMPRE .GT. 7) NFD = NFAC
      DO 23 NAR = 1,NFD
         ITC = ISOCO + NDIM*(NAR-1)
         ITN = INRCO + (NAR-1)
         WRITE(IMPRIM,1005) NAR,M(ITN),(M(ITC+K-1),K=1,NDIM)
   23 CONTINUE
      WRITE(IMPRIM,1006)
      DO 70 NAR = 1,NFD
         ITVN = (IVECN + NBREMO*NDIM*(NAR-1)-1)/2
         WRITE(IMPRIM,1007) NAR,(DM(ITVN+K),K=1,NDIM)
   70 CONTINUE
      WRITE(IMPRIM,1008)
      DO 71 NAR = 1,NFD
         ITSUR = (ISURF + NBREMO*NDIM*(NAR-1)-1)/2
         WRITE(IMPRIM,1007) NAR,(DM(ITSUR+K),K=1,NDIM)
   71 CONTINUE
      WRITE(IMPRIM,1012)
      END IF
C
      CALL TUER('CSCO',M)
      CALL TUER('NRCO',M)
C
      IF ( IEBDCL .NE. 0 ) THEN
C
C    NOEUDS ET D.L. A BLOQUEER (S.P. BLOQ1D)
C   ----------------------------------------
      INOBL =0
      IF(NCART.GT.0) THEN
      LNOBL =6*NCART
      CALL ADRESS(1,'NOBL',INOBL,LNOBL,M)
      IA    =1
      DO 32 I=1,NCART
         IF(NNNFI.EQ.1) READ(NFBDCL) LE,L3,(M(IABCL3+J-1),J=1,L3),
     +                                  L4,(M(IABCL4+J-1),J=1,L4)
C
         NTCART=M(IABCL3+IA-1)
         NOEUD1=M(IABCL3+IA)
         GO TO (27,28,29,30),NTCART
C TYPE 1
   27 NOEUD2=NOEUD1
      NOEUD3=1
      ND1=M(IABCL3+IA+1)
      ND2=ND1
      ND3=1
      L=3
      GO TO 31
C TYPE 2
   28 NOEUD2=M(IABCL3+IA+1)
      NOEUD3=M(IABCL3+IA+2)
      ND1=M(IABCL4+IA+3)
      ND2=ND1
      ND3=1
      L=5
         GO TO 31
C TYPE 3
   29 NOEUD2=NOEUD1
      NOEUD3=1
      ND1=M(IABCL3+IA+1)
      ND2=M(IABCL3+IA+2)
      ND3=M(IABCL3+IA+3)
      L=5
      GO TO 31
C TYPE 4
   30 NOEUD2=M(IABCL3+IA+1)
      NOEUD3=M(IABCL3+IA+2)
      ND1=M(IABCL3+IA+3)
      ND2=M(IABCL3+IA+4)
      ND3=M(IABCL3+IA+5)
      L=7
C
C
   31 CONTINUE
      IC = INOBL + 6*(I-1) - 1
      M(IC+1)=NOEUD1
      M(IC+2)=NOEUD2
      M(IC+3)=NOEUD3
      M(IC+4)=ND1
      M(IC+5)=ND2
      M(IC+6)=ND3
        IF (NNNFI.EQ.1) GOTO 32
        IA = IA+L
   32 CONTINUE
      END IF
      END IF
C
C
C     DEBUT DE L'ALGORITHME
C     =====================
C
C  1. TABLEAUX ET PARAMETRES AUXILIAIRES
C     -------------------------------------
      LLBE  = NTDL*NBREMO
      IAVUM = 0
      CALL ADRESS(NTYB,'VUM ',IAVUM,LLBE,M)
      IAVUM1= 0
      CALL ADRESS(NTYB,'VUM1',IAVUM1,LLBE,M)
C
      IABFIX = 0
      CALL ADRESS(NTYB,'BFIX',IABFIX,LLBE,M)
C
      IAVEPM = 0
      CALL ADRESS(NTYB,'VEPM',IAVEPM,LVECN,M)
C
      LCOTN = NDSM*LVECN
      IACOTN= 0
      CALL ADRESS(NTYB,'COTN',IACOTN,LCOTN,M)
C
      IF ( OPTICO .GT. 0.D+00 )  OPTICO = 1.D+00/OPTICO
      IA4   = (IABCL4-1)/2
      VTG   = 1.E+30
      NIVOA = 0
      EPS   = 1.E-05
      NENTRE= 0
      IMPRES= MAX(0,IMPRE-8)
      NIVOB = 1
      NDSMA = 1
      NIVEAU= 2
C
C  2. MODIFICATION-COND. AUX LIMITES - FACTORISATION DE LA MATRICE
C     ------------------------------------------------------------
C
      CALL SIGEL3(NDIM,NFAC,M(ISOCO),M(IVECN),OMEGA,
     +            M(IAMUA4),M(IAMUA5))
C
      IF ( IEBDCL .NE. 0 ) THEN
C
      LL    = 0
      DO 33 I = 1,NCART
         IC = INOBL + 6*(I-1) - 1
         LL = LL + 1
         CALL BLOQ1D(M(IC+1),M(IC+2),M(IC+3),M(IC+4),M(IC+5),
     +               M(IC+6),DM(IA4+LL-1),NIVOA,VTG,IMPRES,NTDL,
     +               LBDPDL,NCODSA,M(IAMUA4),M(IAMUA5),NDSM,
     +               M(IAB4),M(IAMUA5),M(IAB4))
   33 CONTINUE
      END IF
C
C
      CALL CHMC1D(M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,
     +            IMPRES,M(IAMUA5),NRETOU)
C
C
C  3. TRAITEMENT PAR CAS DE CHARGE
C     ----------------------------
C
      DO 80 ICAC = 1,NDSM
         IF(IMPRE .GT. 3) WRITE(IMPRIM,1009) ICAC
         IF(IMPRE .GE. 7) WRITE(IMPRIM,1015)
C
C  3.1. INITIALISATION DES MULTIPLICATEURS
C       ----------------------------------
         LLLVEC = LVECN/NBREMO
         DO 34 K = 1,LLLVEC
            DM((IAVEPM - 1)/2 + K) = 1.D+00
   34    CONTINUE
         DO 35 J = 1,NTDL
            IZ = NDSM*(J-1) + ICAC
            DM((IABFIX - 1)/2 + J) = DM((IABF - 1)/2 + IZ)
   35    CONTINUE
C
C  3.2. BOUCLE DES ITERATIONS
C       ---------------------
         DO 100 ITT = 1,NMAXIT
C
C       3.2.1. CALCUL ET BLOCAGE DU ITT-IEME SECOND MEMBRE
C              -------------------------------------------
            CALL SIGEL4(NDIM,NFAC,NTDL,M(ISOCO),M(IVECN),M(IAVEPM),
     +                  M(IABFIX),M(IAVUM))
C
            IF ( IEBDCL .NE. 0 ) THEN
            LL   = 0
            DO 36 I = 1,NCART
               IC = INOBL + 6*(I-1) - 1
               LL = LL + 1
               CALL BLOQ1D(M(IC+1),M(IC+2),M(IC+3),M(IC+4),
     +                     M(IC+5),M(IC+6),DM(IA4+LL-1),NIVOB,
     +                     VTG,IMPRES,NTDL,LBDPDL,NCODSA,
     +                     M(IAMUA4),M(IAMUA5),NDSMA,M(IAVUM),
     +                     M(IAMUA5),M(IAVUM))
   36       CONTINUE
            END IF
C
C     3.2.2.  RESOLUTION DU ITT-IEME SYSTEME LINEAIRE
C             ---------------------------------------
            CALL DRCH1D(M(IAMUA4),M(IAMUA5),M(IAVUM),NTDL,NDSMA,
     +                  NIVEAU,M(IAVUM))
C
C     3.2.3.  CALCUL DE L'ERREUR
C             ------------------
            IF(ITT.GT.1) THEN
            E = 0.D+00
            E1 = 0.D+00
            IAZ  = (IAVUM-1)/2
            IAZ1 = (IAVUM1-1)/2
            DO 50 K = 1,NTDL
               E = E + ABS(DM(IAZ + K) - DM(IAZ1+K))
               E1 = E1 + ABS(DM(IAZ + K))
   50       CONTINUE
            E = E/E1
            IF ( IMPRE .GE. 7 ) WRITE(IMPRIM,1010) ITT,E
            IF(E.LT.1.D-03.OR.ITT.EQ.NMAXIT) GOTO 101
            END IF
C
C     3.2.4.  MISE A JOUR DES MULTIPLICATEURS
C             -------------------------------
            CALL SIGEL5(NDIM,NFAC,OMEGA,OPTICO,M(ISOCO),M(IVECN),
     +                  M(ISURF),M(IAVUM),M(IAVEPM))
C
            KK1   = IAVUM
            IAVUM = IAVUM1
            IAVUM1= KK1
  100    CONTINUE
C
  101 CONTINUE
      DO 102 J = 1,NTDL
         IZ = NDSM*(J-1) + ICAC
         DM((IAB4-1)/2+IZ) = DM((IAVUM-1)/2 + J)
  102 CONTINUE
      DO 103 J = 1,LLLVEC
         IZ = NDSM*(J-1) + ICAC
         DM((IACOTN-1)/2 + IZ) = DM((IAVEPM-1)/2 + J)
  103 CONTINUE
   80 CONTINUE
C
C    SAUVEGARDE DE LA S.D.S. B
C    -------------------------
      IB = IAB1 + 22*NTBS - 1
      M(IB+1) = ICHAR4('COTN')
      M(IB+2) = IACOTN
      M(IB+3) = LCOTN
      M(IB+4) = NTYB
      COMENT  = 'TABLEAU DES DERNIERS MULTIPLICATEURS'
      CALL TRCHTA(COMENT,M(IB+5),18)
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,NMOT)
      IF(NFBS.NE.0) THEN
      LE = NTDL*NDSM*NBREMO
      WRITE(NFBS) LE,(M(IAB4-1+I),I=1,LE)
      NEB=NEB+1
      END IF
C
      CALL TUER('SOCO',M)
      CALL TUER('VECN',M)
      CALL TUER('SUSI',M)
      IF ( IEBDCL .NE. 0 ) CALL TUER('NOBL',M)
      CALL TUER('VUM ',M)
      CALL TUER('VUM1',M)
      CALL TUER('BFIX',M)
      CALL TUER('VEPM',M)
      CALL TUER('COTN',M)
      IF (IMPRE .NE. 0 ) WRITE(IMPRIM,1011)
      END
