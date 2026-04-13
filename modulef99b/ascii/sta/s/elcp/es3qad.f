       SUBROUTINE   ES3QAD (M,NDSM,NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     &                    NCODE,X,Y,Z,VOL,LVOL,SURFAC,LSURFA,BE)
C                                                                $     *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C           LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE              *
C                        TEL 97.05.94.11                               *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        22/01/91                                            *
C                                                                $     *
C     AUTEUR:      B-TATHI/G-RIO                                       *
C                                                                $     *
C     PROJET:      ELEMENT FINI PLAQUE EPAISSE _ MODULEF               *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     BUT: CALCUL DES MATRICES COLONNES DE SECOND MEMBRE D'UN          *
C          ELEMENT QUAD3QAD OU RECT3QAD
C                                                                      *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      INTEGER     M(*)
      INTEGER     NOCAL,NMMAST,NTYTA,NINDI,NSTOC,NCODE
      INTEGER     LVOL,LSURFA
      INTEGER     NDSM
      REAL        X(*),Y(*),Z(*)
      DOUBLE PRECISION      VOL(NDSM,3,4),SURFAC(NDSM,3,4,1)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION      BE(*)
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER     NBNE,NBC
      INTEGER     NTYP
      INTEGER     IATA,IAPHIM,IAPM,IALSM,IAXN,IAXI,
     &            IAPI,IADTN,IAD2TN,IADTA,IAD2TA,IAPHI,IADPHI, 
     &            IANBPN,IAP0,IAD1P0,IAD2P0,
     &            IABB,IACC,IACOTE,IAPF,IAD1PF,IAD2PF,
     &            IAD,IAD1,IAD2,IALS,IAT,IASG
      SAVE        IATA,IAPHIM,IAPM,IALSM,IAXN,IAXI, 
     &            IAPI,IADTN,IAD2TN,IADTA,IAD2TA,IAPHI,IADPHI, 
     &            IANBPN,IAP0,IAD1P0,IAD2P0, 
     &            IABB,IACC,IACOTE,IAPF,IAD1PF,IAD2PF,
     &            IAD,IAD1,IAD2,IALS,IAT,IASG
      INTEGER     LTA,LPHIM,LPM,LLSM,LXN,LXI, 
     &            LPI,LDTN,LD2TN,LDTA,LD2TA,LPHI,LDPHI, 
     &            LNBPN,LP0,LD1P0,LD2P0, 
     &            LBB,LCC,LCOTE,LPF,LD1PF,LD2PF,
     &            LD,LD1,LD2,LLS,LT,LSG
      INTEGER     NBI,NBP,NN,NBDLN,MAXII,NNDIM,NRET,
     &            NCO0,NCO1
      INTEGER     IAIPAS,LIPAS
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     VERIFICATION:                                                    *
C                                                                      *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     MODIFICATIONS:                                                   *
C                                                                      *
C     !  DATE  !   AUTEUR   !       BUT                          !     *
C     ------------------------------------------------------------     *
C     !        !            !                                    !     *
C     !        !            !                                    !     *
C                                                                      *
C                                                               $$     *
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
       NCO0=200070
       NCO1=200071
       IF (NCODE.EQ.NCO0) THEN
C -------CAS D'UN ELEMENT LINEAIRE,INTERPOLATION SEMI-C1 EN U3--------
          NMMAST=28*NDSM*NBREMO
       ELSE IF (NCODE.EQ.NCO1) THEN
C -------CAS D'UN ELEMENT LINEAIRE,INTERPOLATION C1 EN U3-------------
          NMMAST=32*NDSM*NBREMO
       END IF
       NSTOC=-1
C--------------------------------------------------------
C   M(IAIPAS) : INDICATEUR POUR LE SP DE RAIDEUR
C   M(IAIPAS+1) : INDICATEUR POUR LE SP DE SECOND MEMBRE
C   M(IAIPAS+2) : INDICATEUR POUR LE SP DE CONTRAINTE
C--------------------------------------------------------
       NTYP=1
       IAIPAS=0
       LIPAS=3
       CALL READRE(NTYP,'IPAS',IAIPAS,LIPAS,M,NRET)
C -------- CAS OU NOCAL=1 ----
       IF (NOCAL.EQ.1) THEN
         NINDI=2
         LVOL=NDSM*3*4*NBREMO
         LSURFA=NDSM*3*4*NBREMO
         M(IAIPAS+1)=8
       ELSE
C -------- CAS OU NOCAL=2 ----
C
C -------CAS D'UN ELEMENT LINEAIRE,INTERPOLATION SEMI-C1 EN U3--------
        IF (NCODE.EQ.NCO0) THEN
          NBNE=4
          NBP=3
          NBDLN=7
        ELSE IF (NCODE.EQ.NCO1) THEN
C -------CAS D'UN ELEMENT LINEAIRE,INTERPOLATION C1 EN U3--------------
            NBNE=4
            NBP=4
            NBDLN=8
        END IF
           NBI=4
           NBC=1
         IF ((M(IAIPAS).NE.7).OR.(M(IAIPAS+1).NE.7)) THEN
           NN=2
           MAXII=5
           NNDIM=(MAXII+1)**2
C -------------------------------------------------------------
C CHOIX DES FCT D'INTERPOLATION ET DES PT D'INTEG
C--------------------------------------------------------------
           NTYP=NTYTA
           IATA=0
           LTA=NNDIM*NBNE*2
           CALL READRE(NTYP,'TA  ',IATA,LTA,M,NRET)
           NTYP=NTYTA
           IAPHIM=0
           LPHIM=NNDIM*NBNE*2
           CALL READRE(NTYP,'PHIM',IAPHIM,LPHIM,M,NRET)
           NTYP=NTYTA
           IAPM=0
           LPM=NNDIM*NBNE*NBP*2
           CALL READRE(NTYP,'PM  ',IAPM,LPM,M,NRET)
           NTYP=NTYTA
           IALSM=0
           LLSM=NNDIM*NBNE*2
           CALL READRE(NTYP,'LSM  ',IALSM,LLSM,M,NRET)
           NTYP=NTYTA
           IAXN=0
           LXN=NN*NBNE*2
           CALL READRE(NTYP,'XN  ',IAXN,LXN,M,NRET)
           NTYP=NTYTA
           IAXI=0
           LXI=NN*NBI*2
           CALL READRE(NTYP,'XI  ',IAXI,LXI,M,NRET)
           NTYP=NTYTA
           IAPI=0
           LPI=NBI*2
           CALL READRE(NTYP,'PI  ',IAPI,LPI,M,NRET)
           NTYP=NTYTA
           IADTN=0
           LDTN=NN*NBNE*NBNE*2
           CALL READRE(NTYP,'DTN ',IADTN,LDTN,M,NRET)
           NTYP=NTYTA
           IAD2TN=0
           LD2TN=NN*NN*NBNE*NBNE*2
           CALL READRE(NTYP,'D2TN',IAD2TN,LD2TN,M,NRET)
           NTYP=NTYTA
           IADTA=0
           LDTA=NN*NBNE*NBI*2
           CALL READRE(NTYP,'DTA ',IADTA,LDTA,M,NRET)
           NTYP=NTYTA
           IAD2TA=0
           LD2TA=NN*NN*NBNE*NBI*2
           CALL READRE(NTYP,'D2TA',IAD2TA,LD2TA,M,NRET)
           NTYP=NTYTA
           IAPHI=0
           LPHI=NBNE*NBI*2
           CALL READRE(NTYP,'PHI ',IAPHI,LPHI,M,NRET)
           NTYP=NTYTA
           IADPHI=0
           LDPHI=NN*NBNE*NBI*2
           CALL READRE(NTYP,'DPHI',IADPHI,LDPHI,M,NRET)
           NTYP=NTYTA
           IANBPN=0
           LNBPN=2*NBNE
           CALL READRE(NTYP,'NBPN',IANBPN,LNBPN,M,NRET)
           NTYP=NTYTA
           IAP0=0
           LP0=NBNE*NBP*NBI*2
           CALL READRE(NTYP,'P0  ',IAP0,LP0,M,NRET)
           NTYP=NTYTA
           IAD1P0=0
           LD1P0=NN*NBNE*NBP*NBI*2
           CALL READRE(NTYP,'D1P0',IAD1P0,LD1P0,M,NRET)
           NTYP=NTYTA
           IAD2P0=0
           LD2P0=NN*NN*NBNE*NBP*NBI*2
           CALL READRE(NTYP,'D2P0',IAD2P0,LD2P0,M,NRET)
           NTYP=NTYTA
           IALS=0
           LLS=NBNE*NBI*2
           CALL READRE(NTYP,'LS  ',IALS,LLS,M,NRET)
         END IF
           CALL ELEMEN(NBNE,NBP,NBI,M(IATA),M(IAPHIM),M(IAPM),
     &                 M(IALSM),M(IAXN),M(IAXI),M(IAPI),M(IADTN),
     &                 M(IAD2TN),M(IADTA),M(IAD2TA),M(IAPHI),M(IADPHI),
     &                 M(IANBPN),M(IAP0),M(IAD1P0),M(IAD2P0),M(IALS))

C ------------------------------------------------------------------
C        DEFINITION DES COEFFICIENTS DE CONTINUITE BB ET CC
C ------------------------------------------------------------------
         IF ((M(IAIPAS).NE.7).OR.(M(IAIPAS+1).NE.7)) THEN
           NTYP=NTYTA
           IABB=0
           LBB=NBNE*NN*2
           CALL READRE(NTYP,'BB  ',IABB,LBB,M,NRET)
           NTYP=NTYTA
           IACC=0
           LCC=NBNE*NN*NN*NN*2
           CALL READRE(NTYP,'CC  ',IACC,LCC,M,NRET)
           NTYP=NTYTA
           IACOTE=0
           LCOTE=NN*2
           CALL READRE(NTYP,'COTE',IACOTE,LCOTE,M,NRET)
         END IF
         CALL COEFBC(M(IABB),M(IACC),M(IACOTE))
C -----------------------------------------------------------
C       CALCUL DES MATRICES DE SECOND MEMBRE
C -----------------------------------------------------------
         IF ((M(IAIPAS).NE.7).OR.(M(IAIPAS+1).NE.7)) THEN
           NTYP=NTYTA
           IAPF=0
           LPF=NBNE*NBP*NBI*2
           CALL READRE(NTYP,'PF  ',IAPF,LPF,M,NRET)
           NTYP=NTYTA
           IAD1PF=0
           LD1PF=NN*NBNE*NBP*NBI*2
           CALL READRE(NTYP,'D1PF',IAD1PF,LD1PF,M,NRET)
           NTYP=NTYTA
           IAD2PF=0
           LD2PF=NN*NN*NBNE*NBP*NBI*2
           CALL READRE(NTYP,'D2PF',IAD2PF,LD2PF,M,NRET)
           NTYP=NTYTA
           IAD=0
           LD=NN*NBNE*2
           CALL READRE(NTYP,'D   ',IAD,LD,M,NRET)
           NTYP=NTYTA
           IAD1=0
           LD1=NN*NBNE*NBP*2
           CALL READRE(NTYP,'D1  ',IAD1,LD1,M,NRET)
           NTYP=NTYTA
           IAD2=0
           LD2=NN*NN*NBNE*NBP*2
           CALL READRE(NTYP,'D2  ',IAD2,LD2,M,NRET)
           NTYP=NTYTA
           IAT=0
           LT=3*NBNE*2
           CALL READRE(NTYP,'T   ',IAT,LT,M,NRET)
           NTYP=NTYTA
           IASG=0
           LSG=NBDLN*NBNE*2
           CALL READRE(NTYP,'SG  ',IASG,LSG,M,NRET)
         END IF
         CALL SMS (NDSM,NBNE,X,Y,Z,NBC,M(IACOTE),M(IANBPN),NBP,NBI,
     &             M(IAPI),M(IAPHI),M(IADPHI),M(IAPF),M(IAD1PF),
     &             M(IAD2PF),M(IADTN),M(IAD2TN),M(IADTA),M(IAD2TA),
     &             M(IAP0),M(IAD1P0),M(IAD2P0),M(IAD),
     &             M(IAD1),M(IAD2),M(IABB),M(IACC),VOL,
     &             M(IALS),M(IAT),M(IASG),BE)
C        -----------------------------------------------------------
C        ON INDIQUE POUR LES PROCHAINS APPELS QU'IL N'EST PAS
C        NECESSAIRE D'ADRESSER LES TABLEAUX
C        -----------------------------------------------------------
         M(IAIPAS+1)=7
       END IF
       RETURN
       END
