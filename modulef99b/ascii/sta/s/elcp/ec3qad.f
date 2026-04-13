       SUBROUTINE   EC3QAD (M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     &                     X,Y,Z,VOL,LVOL,NSIGMA,CSIGMA,SIGMA,NCODE)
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
C     BUT: CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR D'UN            *
C          ELEMENT QUAD3QAD OU RECT3QAD                                *
C                                                                      *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      INTEGER     M(*),NOTEL(*)
      INTEGER     NOCAL,NMMAST,NTYTA,NINDI,NSTOC,LVOL,NCODE
      REAL        X(*),Y(*),Z(*)
      DOUBLE PRECISION      VOL(*)
C                                                                      *
C                  ..................................... EN SORTIE     *
C NSIGMA  :TABLEAU DESCRIPTIF DE CSIGMA ET SIGMA -TYPE ENTIER
C CSIGMA  :COORDONNEES DES POINTS DE CALCUL-TYPE REEL
C SIGMA   :TABLEAU DES CONTRAINTES-TYPE REEL DOUBLE PRECISION
      INTEGER     NSIGMA(*)
      REAL        CSIGMA(3,*)
      DOUBLE PRECISION      SIGMA(6,*)
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER     NBNE
      INTEGER     NTYP
      INTEGER     IATA,IAPHIM,IAPM,IALSM,IAXN,IAXI,
     &            IAPI,IADTN,IAD2TN,IADTA,IAD2TA,IAPHI,IADPHI,
     &            IANBPN,IAP0,IAD1P0,IAD2P0,IAE,IAE3,
     &            IAELAS,IACOTE,IAPF,IAD1PF,IAD2PF,
     &            IAD,IAD1,IAD2,IALS
      SAVE        IATA,IAPHIM,IAPM,IALSM,IAXN,IAXI,
     &            IAPI,IADTN,IAD2TN,IADTA,IAD2TA,IAPHI,IADPHI,
     &            IANBPN,IAP0,IAD1P0,IAD2P0,IAE,IAE3,
     &            IAELAS,IACOTE,IAPF,IAD1PF,IAD2PF,
     &            IAD,IAD1,IAD2,IALS
      INTEGER     LTA,LPHIM,LPM,LLSM,LXN,LXI,
     &            LPI,LDTN,LD2TN,LDTA,LD2TA,LPHI,LDPHI,
     &            LNBPN,LP0,LD1P0,LD2P0,LE,LE3,
     &            LELAS,LCOTE,LPF,LD1PF,LD2PF,
     &            LD,LD1,LD2,LLS
      INTEGER     NBI,NBP,NN,NBDLN,MAXII,NNDIM,NRET,MM
      INTEGER     IAIPAS,LIPAS,NCO0,NCO1
      INTEGER     MOTEL
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
       NCO0=200070
       NCO1=200071
       IF (NCODE.EQ.NCO0) THEN
C -------CAS D'UN ELEMENT LINEAIRE,INTERPOLATION SEMI-C1 EN U3--------
C          NMMAST=1368
          NMMAST = 22 + 672*NBREMO
       ELSE IF (NCODE.EQ.NCO1) THEN
C -------CAS D'UN ELEMENT LINEAIRE,INTERPOLATION C1 EN U3-------------
          NMMAST = 22 + 768*NBREMO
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
         NINDI=1
         LVOL=21*NBREMO
         M(IAIPAS+2)=8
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
        IF ((M(IAIPAS+1).NE.7).OR.(M(IAIPAS+2).NE.7)) THEN
         NN=2
         MAXII=5
         MM=6
         NNDIM=(MAXII+1)**2
C -------------------------------------------------------------
C CHOIX DES FCT D'INTERPOLATION ET DES PT D'INTEG
C--------------------------------------------------------------
         NTYP=NTYTA
         IATA=0
         LTA=2*NNDIM*NBNE
         CALL READRE(NTYP,'TA  ',IATA,LTA,M,NRET)
         NTYP=NTYTA
         IAPHIM=0
         LPHIM=2*NNDIM*NBNE
         CALL READRE(NTYP,'PHIM',IAPHIM,LPHIM,M,NRET)
         NTYP=NTYTA
         IAPM=0
         LPM=2*NNDIM*NBNE*NBP
         CALL READRE(NTYP,'PM  ',IAPM,LPM,M,NRET)
         NTYP=NTYTA
         IALSM=0
         LLSM=2*NNDIM*NBNE
         CALL READRE(NTYP,'LSM  ',IALSM,LLSM,M,NRET)
         NTYP=NTYTA
         IAXN=0
         LXN=2*NN*NBNE
         CALL READRE(NTYP,'XN  ',IAXN,LXN,M,NRET)
         NTYP=NTYTA
         IAXI=0
         LXI=2*NN*NBI
         CALL READRE(NTYP,'XI  ',IAXI,LXI,M,NRET)
         NTYP=NTYTA
         IAPI=0
         LPI=2*NBI
         CALL READRE(NTYP,'PI  ',IAPI,LPI,M,NRET)
         NTYP=NTYTA
         IADTN=0
         LDTN=2*NN*NBNE*NBNE
         CALL READRE(NTYP,'DTN ',IADTN,LDTN,M,NRET)
         NTYP=NTYTA
         IAD2TN=0
         LD2TN=2*NN*NN*NBNE*NBNE
         CALL READRE(NTYP,'D2TN',IAD2TN,LD2TN,M,NRET)
         NTYP=NTYTA
         IADTA=0
         LDTA=2*NN*NBNE*NBI
         CALL READRE(NTYP,'DTA ',IADTA,LDTA,M,NRET)
         NTYP=NTYTA
         IAD2TA=0
         LD2TA=2*NN*NN*NBNE*NBI
         CALL READRE(NTYP,'D2TA',IAD2TA,LD2TA,M,NRET)
         NTYP=NTYTA
         IAPHI=0
         LPHI=2*NBNE*NBI
         CALL READRE(NTYP,'PHI ',IAPHI,LPHI,M,NRET)
         NTYP=NTYTA
         IADPHI=0
         LDPHI=2*NN*NBNE*NBI
         CALL READRE(NTYP,'DPHI',IADPHI,LDPHI,M,NRET)
         NTYP=NTYTA
         IAP0=0
         LP0=2*NBNE*NBP*NBI
         CALL READRE(NTYP,'P0  ',IAP0,LP0,M,NRET)
         NTYP=NTYTA
         IAD1P0=0
         LD1P0=2*NN*NBNE*NBP*NBI
         CALL READRE(NTYP,'D1P0',IAD1P0,LD1P0,M,NRET)
         NTYP=NTYTA
         IAD2P0=0
         LD2P0=2*NN*NN*NBNE*NBP*NBI
         CALL READRE(NTYP,'D2P0',IAD2P0,LD2P0,M,NRET)
         NTYP=NTYTA
         IALS=0
         LLS=2*NBNE*NBI
         CALL READRE(NTYP,'LS  ',IALS,LLS,M,NRET)
         NTYP=NTYTA
         IANBPN=0
         LNBPN=2*NBNE
         CALL READRE(NTYP,'NBPN',IANBPN,LNBPN,M,NRET)
       END IF
       CALL ELEMEN(NBNE,NBP,NBI,M(IATA),M(IAPHIM),M(IAPM),
     &             M(IALSM),M(IAXN),M(IAXI),M(IAPI),M(IADTN),
     &             M(IAD2TN),M(IADTA),M(IAD2TA),M(IAPHI),M(IADPHI),
     &             M(IANBPN),M(IAP0),M(IAD1P0),M(IAD2P0),M(IALS))  
C -------------------------------------------------------------------
C        DEFINITION DE LA LOI DE COMPORTEMENT
C -------------------------------------------------------------------
         IF ((M(IAIPAS).NE.7).OR.(M(IAIPAS+2).NE.7)) THEN
           NTYP=NTYTA
           IAE=0
           LE=NN*NN*NN*NN*2
           CALL READRE(NTYP,'E   ',IAE,LE,M,NRET)
           NTYP=NTYTA
           IAE3=0
           LE3=NN*NN*2
           CALL READRE(NTYP,'E3  ',IAE3,LE3,M,NRET)
           NTYP=NTYTA
           IAELAS=0
           LELAS=MM*MM*2
           CALL READRE(NTYP,'ELAS',IAELAS,LELAS,M,NRET)
         END IF
         IF (NOTEL(1).LT.-1) THEN
            MOTEL = -1
         ELSE
            MOTEL = 1
         END IF
         CALL CONPOR(VOL,MOTEL,M(IAELAS),M(IAE),M(IAE3))
C ---------------------------------------------------------------
C     CALCUL DES TABLEAUX CSIGMA(COORDONNEES DES POINTS OU SONT
C                                CALCULEES LES CONTRAINTES)
C                      ET DSIGMA(CONTRAINTES ELEMENTAIRES)
C ---------------------------------------------------------------
         NSIGMA(1)=1
         NSIGMA(2)=10
         NSIGMA(3)=10+3*NBI
         NSIGMA(4)=2
         NSIGMA(5)=3
         NSIGMA(6)=NBI
         NSIGMA(7)=NTYTA
         NSIGMA(8)=6
         NSIGMA(9)=NBDLN*NBNE
         NSIGMA(10)=0
         IF ((M(IAIPAS).NE.7).OR.(M(IAIPAS+2).NE.7)) THEN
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
           IACOTE=0
           LCOTE=NN*2
           CALL READRE(NTYP,'COTE',IACOTE,LCOTE,M,NRET)
         END IF
         IF (NOTEL(1).EQ.-1) THEN
C     ---- CAS ISOTROPE ----
           CALL VECVEC(VOL(3),M(IACOTE),2)
         ELSE IF (NOTEL(1).LT.-1) THEN
C     ---- CAS ORTHOTROPE --
           CALL VECVEC(VOL(10),M(IACOTE),2)
         END IF
         CALL CONTRA(NBDLN,NBNE,X,Y,Z,M(IACOTE),M(IAE),M(IAE3),NBP,
     &               M(IANBPN),NBI,M(IADTN),M(IAD2TN),M(IADTA),
     &               M(IAD2TA),M(IAPHI),M(IADPHI),M(IAP0),
     &               M(IAD1P0),M(IAD2P0),M(IAPF),M(IAD1PF),
     &               M(IAD2PF),M(IAD),M(IAD1),M(IAD2),SIGMA,CSIGMA)
C        -----------------------------------------------------------
C        ON INDIQUE POUR LES PROCHAINS APPELS QU'IL N'EST PAS
C        NECESSAIRE D'ADRESSER LES TABLEAUX
C        -----------------------------------------------------------
         M(IAIPAS+2)=7
       END IF
       RETURN
       END
