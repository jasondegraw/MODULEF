      SUBROUTINE EVCEAS(M,MUA,A,AF,INDA,MUB,B,INDB,F,INDF,NCL,
     +                  NCLRL,NPAS,NTDL)
C  ...................................................................
C  BUT : CALCULS ELEMENTAIRES (MASSE, RAIDEUR, 2ND-MEMBRE )
C  ---   ASSEMBLAGES CORRESPONDANTS
C        FACTORISATION DE MASSE ET CALCUL DE F=M-1*F (SI GEAR)
C  ...................................................................
C   P.L. GEORGE . INRIA  NOVEMBRE 1980
C   A. HASSIM - P. SAUTON MARS 199
C  ...................................................................
      DIMENSION M(*),MUA(*),A(*),AF(*),MUB(*),B(*),F(*),IOPT(4)
     +         ,NZB(16),NZMUA(19)
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      COMMON/EVASSE/NFMAIL,NIMAIL,NFCOOR,NICOOR,NFMILI,NIMILI,
     +              NFFORC,NIFORC,NFTAE,NITAE,NFNDL1,NINDL1,
     +              NFBDCL,NIBDCL,NIMUAM,NIMUAK,NIB,NPROV,NFPOBA,
     +              NFTAES,NITAES
      EQUIVALENCE (NEB,NZB(1)),(NEMUA,NZMUA(1))
C
      INDM = MOD(INDA,2)
      IND  = INDM+INDB+INDF
      IF ( IND .EQ. 0 ) RETURN
C
      IOPT(1) = INDM * (1 + INDA / 2)
      IOPT(2) = INDB
      IOPT(3) = MIN(INDF,1)
      IOPT(4) = 0
      NFX     = 0
      CALL EVOM1(M,M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFMILI,NIMILI,
     +           NFFORC,NIFORC,NFTAE,NITAE,NFNDL1,NINDL1,NFBDCL,NIBDCL,
     +           NFX,NIMUAM,NFX,NIMUAK,NFX,NIB,IOPT,INDM,INDB,INDF,
     +           NPAS,NCLRL,NPROV,NFPOBA,NFTAES,NITAES)
C
CPS      IF ( INDA .NE. 0 ) THEN
      IF ( INDA .NE. 0 .OR. NPAS .EQ. 1 ) THEN
         CALL SDREST(M,'MUA ',NFX,NIMUAM,NZMUA,19,NC,IC)
         NTDL  = M( IAMUA2 + 10 )
         IAMU4M = IAMUA4
         EPS    = 1.E-06
         NENTRE = 0
         CALL CHMC1R(M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,0,AF,NRETOU)
      END IF
C
      IF ( INDB .NE. 0 ) THEN
         CALL SDREST(M,'MUA ',NFX,NIMUAK,NZMUA,19,NC,IC)
         NTDL  = M( IAMUA2 + 10 )
      END IF
C
CPS      IF ( INDF .NE. 0 ) THEN
      IF ( INDF .NE. 0 .OR. NPAS .EQ. 1 ) THEN
         CALL SDREST(M,'B   ',NFX,NIB,NZB,16,NC,IC)
      END IF
C
      IF ( INDF .EQ. 2 ) RETURN
      IF ( (INDF.EQ.0) .AND. (INDA.EQ.0)) THEN
C        LA MASSE ET LE SECOND MEMBRE SONT CSTS ON SORT
         RETURN
      ELSE
CPS       ON RESTAURE LES MATRICES UTILISEES PAR DRCH1R
         IF ( INDA .EQ. 0 .AND. NPAS .GT. 1)  THEN
            CALL SDREST(M,'MUA ',NFX,NIMUAM,NZMUA,19,NC,IC)
            NTDL  = M( IAMUA2 + 10 )
            IAMU4M = IAMUA4
         ENDIF
         IF ( INDF .EQ. 0 .AND. NPAS .GT. 1) THEN
            CALL SDREST(M,'B   ',NFX,NIB,NZB,16,NC,IC)
         ENDIF
C        
         NIVEAU = 3
         NDSM   = 1
         CALL DRCH1R(M(IAMU4M),AF,M(IAB4),NTDL,NDSM,NIVEAU,M(IAB4))
      END IF
      END
