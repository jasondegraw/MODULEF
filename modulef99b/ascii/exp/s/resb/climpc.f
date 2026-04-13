      SUBROUTINE CLIMPC(M,NIVO,VTG,NFNDL1,NINDL1,NFMUA,NIMUA,NFB,NIB,
     +                  NFBDCL,NIBDCL,NFMUAS,NIMUAS,NFBS,NIBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PRISE  EN COMPTE DES CONDITIONS AUX LIMITES
C  ---   TOUS LES TABLEAUX SONT EN M.C.
C        2 TYPES DE CONDITIONS AUX LIMITES : U(NOEUD,DL) = VALEUR OU
C                                            RELATION LINEAIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M     : TABLEAU DE TRAVAIL DE LM MOTS
C  NIVO  : 0 => CONDITIONS AUX LIMITES SUR : A  ( VOIR BROCHURE )
C          1 => CONDITIONS AUX LIMITES SUR : B
C          2 => CONDITIONS AUX LIMITES SUR : A ET B
C          3 => CONDITIONS AUX LIMITES SUR : A ET B
C          4 => CONDITIONS AUX LIMITES SUR : A
C  VTG   : VALEUR DE MULTIPLICATION DES COEFFICIENTS DIAGONAUX DES D.L
C          BLOQUES
C  NF(NI)NDL1 : SUPPORT ET NIVEAU DE LA SDE NDL1 ( SI BESOIN EST )
C  NF(NI)MUA  : SUPPORT ET NIVEAU DE LA SDE MUA
C  NF(NI)B    : SUPPORT ET NIVEAU DE LA SDE B
C  NF(NI)BDCL : SUPPORT ET NIVEAU DE LA SDE BDCL
C  NF(NI)MUAS : SUPPORT ET NIVEAU DE LA SDS MUA
C  NF(NI)BS   : SUPPORT ET NIVEAU DE LA SDS B
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS  NOVEMBRE 1979
C  MODIFICATION : AOUT 90
C  MODIFICATION : TECHSONIC      93 74 94 71 
C                 POUR AJOUT DES COMPLEXES
C  ...................................................................
      DIMENSION M(*),NZMUA(19),NZB(16),NZBDCL(22)
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
C     IMPRESSION ET TESTS SUR LES NO DE FICHIERS
C     ------------------------------------------
C
      IF (IMPRE.GT.2) WRITE (IMPRIM,110) NIVO,VTG,NFNDL1,NINDL1,NFMUA,
     +                                   NIMUA,NFB,NIB,NFBDCL,NIBDCL,
     +                                   NFMUAS,NIMUAS,NFBS,NIBS
      IF (NFMUA.LT.0 .OR. NFMUAS.LT.0 .OR. NFB.LT.0 .OR. NFBS.LT.0) THEN
         WRITE (IMPRIM,120) NFMUA,NFMUAS,NFB,NFBS
         CALL ARRET(120) 
      ENDIF
C
C     INITIALISATIONS
C     ---------------
      NCODSA = 0
C      NCODSB = 0  OPTIMISEUR
      NDSM   = 0
C
C     ADRESSAGE DE LA S.D.E. BDCL
C     ---------------------------
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,NCBDCL,ICBDCL)
      IABDC2 = M(ICBDCL+8)
      NCLRL  = M(IABDC2+2)
      NOPFI  = M(IABDC2+3)
C
C     ADRESSAGE DE LA S.D.E.MUA
C     ---------------------------
      IF (NIVO.NE.1) THEN
         CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
         IF (NFMUA.GT.0) READ (NFMUA) LE,(M(M(ICMUA+17)-1+I),I = 1,LE)
         IF (NIMUA.NE.NIMUAS) THEN
            CALL COPISD(M,'MUA ',6,NIMUA,NCMUA,ICMUA,NIMUAS,NCMUAS,
     +                  ICMUAS)
            CALL INICSD(M,'MUA ',NIMUAS,NZMUA,19,NCMUAS,ICMUAS)
         ELSE
            M(M(ICMUA+2)+30) = M(M(ICMUA+2)+30)+1
            NCMUAS = NCMUA
            ICMUAS = ICMUA
         ENDIF
         IAMUA2 = M(ICMUA+8)
         NOE1   = M(IAMUA2+9)
         NCODSA = M(IAMUA2+5)
C         LBDP   = M(IAMUA2+6)  OPTIMISEUR
         LBDPDL = M(IAMUA2+7)
         ND     = M(IAMUA2+8)
         NTY    = M(IAMUA2)
         CALL TYPMOT(NTY,NBREMO)
         IF ( M(IAMUA2+1) .NE. 1 ) THEN
            WRITE (IMPRIM,130)
            CALL ARRET(130) 
         ENDIF 
      ELSE  
C        INITIALISATION BIDON
         ICMUAS = ICBDCL 
         ICMUA  = ICBDCL
      ENDIF
C
C     ADRESSAGE DE LA S.D.E. B
C     ------------------------
      IF (NIVO.NE.0 .AND. NIVO.NE.4) THEN
         CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB,ICB)
         IF (NFB.GT.0) READ (NFB) LE,(M(M(ICB+14)-1+I),I = 1,LE)
         IF (NIB.NE.NIBS) THEN
            CALL COPISD(M,'B   ',5,NIB,NCB,ICB,NIBS,NCBS,ICBS)
            CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
         ELSE
            M(M(ICB+2)+30) = M(M(ICB+2)+30)+1
            NCBS = NCB
            ICBS = ICB
         END IF
         IAB2 = M(ICB+8)
         NDSM = M(IAB2+2)
         NTY  = M(IAB2)
         CALL TYPMOT(NTY,NBREMO)
         NOE1 = M(IAB2+6)
         ND   = M(IAB2+8)
      ELSE
C
C        ADRESSE BIDON EVITANT LES PROBLEMES LORS DU PASSAGE
C        DES PARAMETRES
C
         ICB  = 1
         ICBS  = 1
      ENDIF
C
C     ADRESSAGE DE LA S.D.E. NDL1
C     --------------------------
      NOE1 = NOE1+1
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     A MATRICE SYMETRIQUE OU NON . BLOCAGE DES U(I) = ALPHA .
C     ------------------------------------------------------
      IF (NTY.EQ.2) THEN
         CALL CLBD1R(M,NFBDCL,M(M(ICBDCL+8)),M(M(ICBDCL+11)),
     +               M(M(ICBDCL+14)),M(M(ICMUAS+14)),M(M(ICMUAS+17)),
     +               M(M(ICBS+14)),IMPRE,M(ICBDCL+14),VTG,NDSM,NIVO,
     +               NTDL,LBDPDL,NCODSA)
      ELSE IF (NTY.EQ.5) THEN
          CALL CLBD1D(M,M,NFBDCL,M(M(ICBDCL+8)),M(M(ICBDCL+11)),
     +               M(M(ICBDCL+14)),M(M(ICMUAS+14)),M(M(ICMUAS+17)),
     +               M(M(ICBS+14)),IMPRE,M(ICBDCL+14),VTG,NDSM,NIVO,
     +               NTDL,LBDPDL,NCODSA)
      ELSE 
          CALL CLBD1C(M,M,NFBDCL,M(M(ICBDCL+8)),M(M(ICBDCL+11)),
     +               M(M(ICBDCL+14)),M(M(ICMUAS+14)),M(M(ICMUAS+17)),
     +               M(M(ICBS+14)),IMPRE,M(ICBDCL+14),VTG,NDSM,NIVO,
     +               NTDL,LBDPDL,NCODSA)
      ENDIF
C
      IF (NCLRL.GT.0) THEN
C
C     BLOCAGE DES RELATIONS LINEAIRES ENTRE DEGRES DE LIBERTE
C     -------------------------------------------------------
         IF (NTY.EQ.2)  THEN
            CALL CLBRLR(M,M(M(ICBDCL+8)),M(M(ICBDCL+17)),
     +                  M(M(ICBDCL+20)),M(ICBDCL+20),NCLRL,NFBDCL,NOPFI,
     +                  NDSM,NTDL,LBDPDL,IMPRE,NIVO,NCODSA, VTG,
     +                  M(M(ICMUA+14)),M(M(ICMUA+17)),M(M(ICB+14)),
     +                  M(M(ICMUAS+17)),M(M(ICMUAS+17)),M(M(ICB+14)),
     +                  ICBDCL)
         ELSE IF (NTY.EQ.5) THEN
            CALL CLBRLD(M,M,M(M(ICBDCL+8)),M(M(ICBDCL+17)),
     +                  M(M(ICBDCL+20)),M(ICBDCL+20),NCLRL,NFBDCL,NOPFI,
     +                  NDSM,NTDL,LBDPDL,IMPRE,NIVO,NCODSA,VTG,
     +                  M(M(ICMUA+14)),M(M(ICMUA+17)),M(M(ICB+14)),
     +                  M(M(ICMUAS+17)),M(M(ICMUAS+17)),M(M(ICB+14)),
     +                  ICBDCL)
         ELSE IF (NTY.EQ.6) THEN
            CALL CLBRLC(M,M(M(ICBDCL+8)),M(M(ICBDCL+17)),
     +                  M(M(ICBDCL+20)),M(ICBDCL+20),NCLRL,NFBDCL,NOPFI,
     +                  NDSM,NTDL,LBDPDL,IMPRE,NIVO,NCODSA,VTG,
     +                  M(M(ICMUA+14)),M(M(ICMUA+17)),M(M(ICB+14)),
     +                  M(M(ICMUAS+17)),M(M(ICMUAS+17)),M(M(ICB+14)),
     +                  ICBDCL)
         ELSE
           WRITE(IMPRIM,150) NTY
           CALL ARRET(150) 
         ENDIF
      ENDIF
C
C      SAUVEGARDE DE LA S.D.S B
C     -------------------------
C
      IF (NIVO.NE.0 .AND. NIVO.NE.4) THEN
         CALL SDSAUV(M,'B   ',NFBS,NIBS,M(ICBS),16,NCBS,ICBS,ICBDCL)
         IF (NFBS.GT.0) THEN
            LE = NBREMO*NDSM*NTDL
            WRITE (NFBS) LE,(M(M(ICBS+14)-1+I),I = 1,LE)
            M(ICBS) = M(ICBS)+1
         ENDIF
      ENDIF
C
C     SAUVEGARDE DE LA S.D.S. MUA
C     ---------------------------
C
      IF (NIVO.NE.1) THEN
         CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,M(ICMUAS),19,NCMUAS,ICMUAS,
     +               ICBDCL)
         IF (NFMUAS.GT.0) THEN
            I = NTDL
            IF (NCODSA.EQ.0) I = 1
            LE = M(M(ICMUAS+14)+I)*NBREMO
            WRITE (NFMUAS) LE,(M(M(ICMUAS+17)-1+I),I = 1,LE)
            M(ICMUAS) = M(ICMUAS)+1
         ENDIF
      ENDIF
      IF (IMPRE.NE.0) WRITE (IMPRIM,140)
C
C 100 FORMAT(1X,78('&')/' MODULE CLIMPC : ',20A4)                       #GB
C 110 FORMAT(' PROCESSING OPTION            (NIVO) : ',I6,/,            #GB
C    +       ' PENALTY VALUE                 (VTG) : ',G15.7,/,         #GB
C    +       ' INPUT D.S. NDL1 (NFNDL1 ET NINDL1 ) : ',2I6,/,           #GB
C    +       ' INPUT D.S. MUA  (NFMUAE ET NIMUAE ) : ',2I6,/,           #GB
C    +       ' INPUT D.S. B    (NFBE   ET NIBE   ) : ',2I6,/,           #GB
C    +       ' INPUT D.S. BDCL (NFBDCL ET NIBDCL ) : ',2I6,/,           #GB
C    +       ' OUTPUT D.S. MUA (NFMUAS ET NIMUAS ) : ',2I6,/,           #GB
C    +       ' OUTPUT D.S. B   (NFBS   ET NIBS   ) : ',2I6,/)           #GB
C 120 FORMAT(/' %% ERROR CLIMPC : NFMUA ',I6,' NFMUAS ',I6,             #GB
C    +' NFB ',I6,' NFBS ',I6,/,                                         #GB
C    +20X,' AL THESE VALUES MUST BE POSITIVE OR ZERO '/)                #GB
C 130 FORMAT(/' %% ERROR CLIMPC : THE NUMBER OF BLOCKS OF THE D.S. MUA  #GB
C    + MUST BE EQUAL TO 1'/)                                            #GB
C 140 FORMAT(' END OF MODULE CLIMPC ',/,1X,78('&'))                     #GB
C 150 FORMAT(/' %% ERROR CLIMPC : TYPE ',I6,'IN LINEAR RELATIONS ',     #GB
C    +        ' NOT IMPLEMENTED '/)                                     #GB
C
  100 FORMAT(1X,78('&')/' MODULE CLIMPC : ',20A4)                       #F
  110 FORMAT(' OPTION DE TRAITEMENT     (NIVO) : ',I6,/,                #F
     +       ' VALEUR DE PENALISATION    (VTG) : ',G15.7,/,             #F
     +       ' S.D.E. NDL1 (NFNDL1 ET NINDL1 ) : ',2I6,/,               #F
     +       ' S.D.E. MUA  (NFMUAE ET NIMUAE ) : ',2I6,/,               #F
     +       ' S.D.E. B    (NFBE   ET NIBE   ) : ',2I6,/,               #F
     +       ' S.D.E. BDCL (NFBDCL ET NIBDCL ) : ',2I6,/,               #F
     +       ' S.D.S. MUA  (NFMUAS ET NIMUAS ) : ',2I6,/,               #F
     +       ' S.D.S. B    (NFBS   ET NIBS   ) : ',2I6,/)               #F
  120 FORMAT(/' %% ERREUR CLIMPC : NFMUA ',I6,' NFMUAS ',I6,            #F
     +' NFB ',I6,' NFBS ',I6,/,                                         #F
     +20X,' TOUTES CES VALEURS DOIVENT ETRE POSITIVES OU NULLES '/)     #F
  130 FORMAT(/' %% ERREUR CLIMPC : LE NOMBRE DE BLOC DE LA S.D.E. MUA DO#F
     +IT ETRE  1'/)                                                     #F
  140 FORMAT(' FIN DU MODULE CLIMPC ',/,1X,78('&'))                     #F
  150 FORMAT(/'%% ERREUR CLIMPC : TYPE ',I6,' NON IMPLEMENTE '          #F
     +        ,'DANS LES RELATIONS LINEAIRES LINEAIRES ')               #F
C
      END
