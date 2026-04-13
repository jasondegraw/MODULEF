       SUBROUTINE   ER3QAD (M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     &                     X,Y,Z,VOL,LVOL,AE,NCODE)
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
C          ELEMENT QUAD3QAD OU RECT3QAD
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
C                                                                      *
      DOUBLE PRECISION      AE(*)
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER     NBNE,NBC
      INTEGER     NTYP
      INTEGER     IATA,IAPHIM,IAPM,IALSM,IAXN,IAXI,
     &            IAPI,IADTN,IAD2TN,IADTA,IAD2TA,IAPHI,IADPHI,
     &            IANBPN,IAP0,IAD1P0,IAD2P0,IAE,IAE3,IAELAS,
     &            IABB,IACC,IACOTE,IAP,IAF,IAH,IAHH,IAFH,
     &            IAFF,IAMM,IAMT,IATT,IAE1,IAEF,IAEH,IAEFF,IAEFH,
     &            IAEHH,IAE3MM,IAE3MT,IAE3TT,IAPF,IAD1PF,IAD2PF,
     &            IAD,IAD1,IAD2,IAPP,IADD,IAPD1,IADD2,IAD1D1,
     &            IAD2D2,IARL,IALS
      SAVE        IATA,IAPHIM,IAPM,IALSM,IAXN,IAXI,
     &            IAPI,IADTN,IAD2TN,IADTA,IAD2TA,IAPHI,IADPHI,
     &            IANBPN,IAP0,IAD1P0,IAD2P0,IAE,IAE3,IAELAS,
     &            IABB,IACC,IACOTE,IAP,IAF,IAH,IAHH,IAFH,
     &            IAFF,IAMM,IAMT,IATT,IAE1,IAEF,IAEH,IAEFF,IAEFH,
     &            IAEHH,IAE3MM,IAE3MT,IAE3TT,IAPF,IAD1PF,IAD2PF,
     &            IAD,IAD1,IAD2,IAPP,IADD,IAPD1,IADD2,IAD1D1,
     &            IAD2D2,IARL,IALS
      INTEGER     LTA,LPHIM,LPM,LLSM,LXN,LXI,
     &            LPI,LDTN,LD2TN,LDTA,LD2TA,LPHI,LDPHI,
     &            LNBPN,LP0,LD1P0,LD2P0,LE,LE3,LELAS,
     &            LBB,LCC,LCOTE,LP,LF,LH,LHH,LFH,
     &            LFF,LMM,LMT,LTT,LE1,LEF,LEH,LEFF,LEFH,
     &            LEHH,LE3MM,LE3MT,LE3TT,LPF,LD1PF,LD2PF,
     &            LD,LD1,LD2,LPP,LDD,LPD1,LDD2,LD1D1,
     &            LD2D2,LRL,LLS
      INTEGER     NBI,NBP,NN,NBDLN,MAXII,MM,NNDIM,NRET,
     &            NCO0,NCO1
      INTEGER     MOTEL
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
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
       NCO0=200070
       NCO1=200071
       IF (NCODE.EQ.NCO0) THEN
C -------CAS D'UN ELEMENT LINEAIRE,INTERPOLATION SEMI-C1 EN U3--------
          NMMAST= 408*NBREMO
       ELSE IF (NCODE.EQ.NCO1) THEN
C -------CAS D'UN ELEMENT LINEAIRE,INTERPOLATION C1 EN U3-------------
          NMMAST= 528*NBREMO
       END IF
       NSTOC=1
       NTYP=1
       IAIPAS=0
       LIPAS=3
       CALL READRE(NTYP,'IPAS',IAIPAS,LIPAS,M,NRET)
C -------- CAS OU NOCAL=1 ----
       IF (NOCAL.EQ.1) THEN
         NINDI=1
         LVOL=21*NBREMO
         M(IAIPAS)=8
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
         NN=2
         MAXII=5
         MM=6
         NNDIM=(MAXII+1)**2
C -------------------------------------------------------------
C CHOIX DES FCT D'INTERPOLATION ET DES PT D'INTEG
C--------------------------------------------------------------
         IF (M(IAIPAS).EQ.8) THEN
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
     &                 M(IALSM),M(IAXN),M(IAXI),M(IAPI),M(IADTN),
     &                 M(IAD2TN),M(IADTA),M(IAD2TA),M(IAPHI),M(IADPHI),
     &                 M(IANBPN),M(IAP0),M(IAD1P0),M(IAD2P0),M(IALS))
C -------------------------------------------------------------------
C        DEFINITION DE LA LOI DE COMPORTEMENT
C -------------------------------------------------------------------
         IF (M(IAIPAS).EQ.8) THEN
           NTYP=NTYTA
           IAE=0
           LE=2*NN*NN*NN*NN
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
C ------------------------------------------------------------------
C        DEFINITION DES COEFFICIENTS DE CONTINUITE BB ET CC
C ------------------------------------------------------------------
         IF (M(IAIPAS).EQ.8) THEN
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
         IF (NOTEL(1).EQ.-1) THEN
C     ---- CAS ISOTROPE ----
           CALL VECVEC(VOL(3),M(IACOTE),2)
         ELSE IF (NOTEL(1).LT.-1) THEN
C     ---- CAS ORTHOTROPE --
           CALL VECVEC(VOL(10),M(IACOTE),2)
         END IF
         CALL COEFBC(M(IABB),M(IACC),M(IACOTE))
C -----------------------------------------------------------------
C       CALCUL DES PRODUITS COMPOSES DES MATRICES E,F,H,M,T
C -----------------------------------------------------------------
         IF (M(IAIPAS).EQ.8) THEN
           NTYP=NTYTA
           IAP=0
           LP=NBDLN*2
           CALL READRE(NTYP,'P   ',IAP,LP,M,NRET)
           NTYP=NTYTA
           IAF=0
           LF=NN*NN*2
           CALL READRE(NTYP,'F   ',IAF,LF,M,NRET)
           NTYP=NTYTA
           IAH=0
           LH=NN*NN*2
           CALL READRE(NTYP,'H   ',IAH,LH,M,NRET)
           NTYP=NTYTA
           IAHH=0
           LHH=NN*NN*NN*NN*2
           CALL READRE(NTYP,'HH  ',IAHH,LHH,M,NRET)
           NTYP=NTYTA
           IAFH=0
           LFH=NN*NN*NN*NN*2
           CALL READRE(NTYP,'FH  ',IAFH,LFH,M,NRET)
           NTYP=NTYTA
           IAFF=0
           LFF=NN*NN*NN*NN*2
           CALL READRE(NTYP,'FF  ',IAFF,LFF,M,NRET)
           NTYP=NTYTA
           IAMM=0
           LMM=NN*NN*NN*NN*2
           CALL READRE(NTYP,'MM  ',IAMM,LMM,M,NRET)
           NTYP=NTYTA
           IAMT=0
           LMT=NN*NN*NN*NN*2
           CALL READRE(NTYP,'MT  ',IAMT,LMT,M,NRET)
           NTYP=NTYTA
           IATT=0
           LTT=NN*NN*NN*NN*2
           CALL READRE(NTYP,'TT  ',IATT,LTT,M,NRET)
           NTYP=NTYTA
           IAE1=0
           LE1=NN*NN*NN*NN*2
           CALL READRE(NTYP,'E1  ',IAE1,LE1,M,NRET)
           NTYP=NTYTA
           IAEF=0
           LEF=NN*NN*NN*NN*2
           CALL READRE(NTYP,'EF  ',IAEF,LEF,M,NRET)
           NTYP=NTYTA
           IAEH=0
           LEH=NN*NN*NN*NN*2
           CALL READRE(NTYP,'EH  ',IAEH,LEH,M,NRET)
           NTYP=NTYTA
           IAEFF=0
           LEFF=NN*NN*NN*NN*2
           CALL READRE(NTYP,'EFF ',IAEFF,LEFF,M,NRET)
           NTYP=NTYTA
           IAEFH=0
           LEFH=NN*NN*NN*NN*2
           CALL READRE(NTYP,'EFH ',IAEFH,LEFH,M,NRET)
           NTYP=NTYTA
           IAEHH=0
           LEHH=NN*NN*NN*NN*2
           CALL READRE(NTYP,'EHH ',IAEHH,LEHH,M,NRET)
           NTYP=NTYTA
           IAE3MM=0
           LE3MM=NN*NN*2
           CALL READRE(NTYP,'E3MM',IAE3MM,LE3MM,M,NRET)
           NTYP=NTYTA
           IAE3MT=0
           LE3MT=NN*NN*2
           CALL READRE(NTYP,'E3MT',IAE3MT,LE3MT,M,NRET)
           NTYP=NTYTA
           IAE3TT=0
           LE3TT=NN*NN*2
           CALL READRE(NTYP,'E3TT',IAE3TT,LE3TT,M,NRET)
         END IF
         CALL EFHMT(NBC,M(IACOTE),M(IAE),M(IAE3),M(IABB),M(IACC),
     &             M(IAP),M(IAH),M(IAF),M(IAFF),M(IAFH),M(IAHH),
     &             M(IAMM),M(IAMT),M(IATT),M(IAE1),M(IAEF),
     &             M(IAEH),M(IAEFF),M(IAEFH),M(IAEHH),
     &             M(IAE3MM),M(IAE3MT),M(IAE3TT))
C -----------------------------------------------------------
C       CALCUL DE LA MATRICE ELEMENTAIRE
C -----------------------------------------------------------
         IF (M(IAIPAS).EQ.8) THEN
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
           IAPP=0
           LPP=NBNE*NBNE*2
           CALL READRE(NTYP,'PP  ',IAPP,LPP,M,NRET)
           NTYP=NTYTA
           IADD=0
           LDD=NN*NBNE*NN*NBNE*2
           CALL READRE(NTYP,'DD  ',IADD,LDD,M,NRET)
           NTYP=NTYTA
           IAPD1=0
           LPD1=NBNE*NN*NBNE*NBP*2
           CALL READRE(NTYP,'PD1 ',IAPD1,LPD1,M,NRET)
           NTYP=NTYTA
           IADD2=0
           LDD2=NN*NBNE*NN*NN*NBNE*NBP*2
           CALL READRE(NTYP,'DD2 ',IADD2,LDD2,M,NRET)
           NTYP=NTYTA
           IAD1D1=0
           LD1D1=NN*NBNE*NBP*NN*NBNE*NBP*2
           CALL READRE(NTYP,'D1D1',IAD1D1,LD1D1,M,NRET)
           NTYP=NTYTA
           IAD2D2=0
           LD2D2=NN*NN*NBP*NN*NN*NBP*NBNE*NBNE*2
           CALL READRE(NTYP,'D2D2',IAD2D2,LD2D2,M,NRET)
           NTYP=NTYTA
           IARL=0
           LRL=NBDLN*NBNE*NBDLN*NBNE*2
           CALL READRE(NTYP,'RL  ',IARL,LRL,M,NRET)
         END IF
         CALL RAIDLO(X,Y,Z,NBNE,NBC,NBP,M(IANBPN),NBI,M(IAPI),M(IAE1),
     &               M(IAEF),M(IAEH),M(IAEFF),M(IAEFH),M(IAEHH),
     &               M(IAE3TT),M(IAE3MT),M(IAE3MM),M(IADTN),
     &               M(IAD2TN),M(IADTA),M(IAD2TA),M(IAPHI),
     &               M(IADPHI),M(IAP0),M(IAD1P0),M(IAD2P0),M(IAPF),
     &               M(IAD1PF),M(IAD2PF),M(IAD),M(IAD1),M(IAD2),
     &               M(IAPP),M(IADD),M(IAPD1),M(IADD2),M(IAD1D1),
     &               M(IAD2D2),M(IARL),AE)
C        ---------------------------------------------
C        ON INDIQUE POUR LES PROCHAINS APPEL QU'IL
C        N'EST PAS NECESSAIRE D'ADRESSER LES TABLEAUX
C        ---------------------------------------------
         M(IAIPAS)=7
       END IF
       RETURN
       END
