      SUBROUTINE DRGAPC(M,NIVEAU,NCLRL,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFB,NIBE,NFBDCL,NIBDCL,NFBS,NIBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : DESCENTE ET OU REMONTEE D UN SYSTEME LINEAIRE
C   ---   DONT LA MATRICE A PROFIL EN MEMOIRE CENTRALE EST FACTORISEE
C         SOUS LA FORME A = L * U
C         L TRIANGULAIRE INFERIEURE A DIAGONALE UNITE
C         U TRIANGULAIRE SUPERIEURE
C         B(NDSM,NTDL) NDSM SECONDS MEMBRES OU CAS DE CHARGES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D ENTREE :
C   -------------------
C   M      : SUPER-TABLEAU DE TRAVAIL
C   NIVEAU : 0 CALCUL DE U * X=B       REMONTEE SEULE
C                                      SI NIBE NON EGAL NIBS => ERREUR
C            1           L * X=B       DESCENTE SEULE
C            2           L * U * X=B   RESOLUTION COMPLETE
C   NCLRL  : NBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C   NF(NI)SD : FICHIER ET NIVEAU DES SD NDL1 MUA B BDCL BS
C              NDL1 = 0 SI ND NON NUL , BDCL UTILE SI NCLRL NON NUL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS  NOVEMBRE 1979
C  ...................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DIMENSION M(*),NZMUA(19),NZB(16)
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU,IAMU,LMU,NA,IAA,LA
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB ,IAB,LB
      COMMON/ALBDCL/NZBDCL(22)
      EQUIVALENCE (NEMUA,NZMUA(1)),(NEB,NZB(1))
C
      KTITRE = KINFO ('TITRE')
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO ('I')
C
C     IMPRESSION DU TITRE
C     -------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KTITRE 
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,101) NIVEAU,NCLRL,NFNDL1,NINDL1,
     +                    NFMUA,NIMUA,NFB,NIBE,NFBDCL,NIBDCL,NFBS,NIBS
      IF(NFMUA.LT.0 .OR. NFB.LT.0 .OR. NFBS.LT.0) THEN
         WRITE (IMPRIM,110) NFB,NFBS,NFMUA
         STOP
      END IF
      IF ((NIVEAU .EQ. 0) .AND. (NIBE .NE. NIBS)) THEN
         WRITE(IMPRIM,150) NIBE,NIBS
          STOP
      ENDIF
C
C     RESTAURATION DE LA S.D.E. MUA
C     -----------------------------
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      IF(NFMUA.GT.0) READ(NFMUA) LE,(M(IAA-1+I),I=1,LE)
      IF ( M(IAMUA2+1) .NE. 1 ) THEN
         WRITE (IMPRIM,120)
         STOP
      END IF
C
C     RESTAURATION DE LA S.D.E. B
C     ---------------------------
      CALL SDREST(M,'B   ',NFB,NIBE,NZB,16,NCBE,ICBE)
      IF (NFB.GT.0) READ(NFB) LE,(M(IAB-1+I),I=1,LE)
      IF ( M(IAMUA0+30) .LT. 3 ) THEN
         WRITE (IMPRIM,130)
         STOP
      END IF
C
      M(IAB0+30)=M(IAB0+30)+1
      ND=M(IAMUA2+8)
C
C     EXISTENCE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C     -----------------------------------------------------
      IF ( NCLRL .NE. 0 ) CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +                   LE,I)
      NOE1=M(IAMUA2+9) + 1
      NTYB=M(IAB2)
      CALL TYPMOT(NTYB,NBREMO)
      NDSM=M(IAB2+2)
C
C     RESTAURATION DE LA S.D.E NDL1
C     -----------------------------
      NTDL=LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     LES NIVEAUX DES S.D B SONT ILS EGAUX?
C     -------------------------------------
      IB0=IAB
      IF ( NIBE .NE. NIBS ) THEN
C
C        NON.COPIE DES 4-ERS TABLEAUX DU NIVEAU NIBE DANS NIBS
C        -----------------------------------------------------
         CALL COPISD(M,'B   ',4,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
         CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
         LB=NTDL*NDSM*NBREMO
         CALL READRE(NTYB,CHAR4(NB),IAB,LB,M,LE)
      ELSE
         NCBS=NCBE
         ICBS=ICBE
      END IF
C
C     TRAITEMENT SUIVANT LE CODE DE STOCKAGE DU PROFIL DE A
C     -----------------------------------------------------
      NCODST=M(IAMUA2+5)
      NCODSB=M(IAB2+10)
C
      IF ( NTYB .EQ. 2 ) THEN
C
         IF ( NCODST .LT. 0 ) THEN
C           ------  TRAITEMENT   POUR    A NON SYMETRIQUE  ------
         DEBUT = DINFO('CPU')
            CALL DRCR3R(M(IAMU),M(IAA),M(IB0),NTDL,NDSM,NIVEAU,M(IAB))
         FIN = DINFO('CPU')
         ELSE IF ( NCODST .EQ. 0 ) THEN
C           ------ TRAITEMENT POUR  A DIAGONALE  ------
            DEBUT = DINFO('CPU')
            CALL AXEBDR(NTDL,NDSM,M(IAA),M(IB0),M(IAB))
            FIN = DINFO('CPU')
         ELSE IF ( NCODST .GT. 0 ) THEN
C           ------ TRAITEMENT   POUR    A SYMETRIQUE  ------
            WRITE (IMPRIM,140) NCODST
            STOP
         END IF
      ELSE
         IF ( NCODST .LT. 0 ) THEN
C           ------  TRAITEMENT  POUR A NON SYMETRIQUE  ------
            DEBUT = DINFO('CPU')
            CALL DRCR3D(M(IAMU),M(IAA),M(IB0),NTDL,NDSM,NIVEAU,M(IAB))
            FIN = DINFO('CPU')
         ELSE IF ( NCODST .EQ. 0 ) THEN
C           ------ TRAITEMENT POUR  A DIAGONALE  ------
            DEBUT = DINFO('CPU')
            CALL AXEBDD(NTDL,NDSM,M(IAA),M(IB0),M(IAB))
            FIN = DINFO('CPU')
         ELSE IF ( NCODST .GT. 0 ) THEN
C           ------ TRAITEMENT   POUR    A SYMETRIQUE  ------
            WRITE (IMPRIM,140) NCODST
            STOP
         END IF
      END IF
      TEMPS=FIN-DEBUT
      WRITE (IMPRIM,1000) TEMPS
C
C     RETOUR AUX DEGRES DE LIBERTE INITIAUX AVANT C.L EN REL LINEAIRE
C     ---------------------------------------------------------------
      IF ( NCLRL .GT. 0 ) THEN
         IF ( NTYB .EQ. 2 ) THEN
            CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB),NZBDCL(2))
         ELSE
            CALL RADLID(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB),NZBDCL(2))
         END IF
      END IF
C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      IF ( NFBS .GT. 0 ) THEN
         LE=NDSM*NTDL*NBREMO
         WRITE(NFBS) LE,(M(IAB-1+I),I=1,LE)
         NEB=NEB+1
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
C
C 100 FORMAT(1X,78('&')/' MODULE DRGAPC : ',20A4/1X,78('&'))            #GB
C 200 FORMAT(1X,78('&')/' END OF MODULE DRGAPC  '/1X,78('&'))           #GB
C 101 FORMAT(/' PROCESSING OPTION                      (NIVEAU) : ',I6/ #GB
C    +       ' PRESENCE OF BOUNDARY CONDITIONS IN L.R. (NCLRL) : ',I6,/,#GB
C    +       ' INPUT D.S. NDL1            (NFNDL1 AND NINDL1) : ',2I6,/,#GB
C    +       ' INPUT D.S. MUA             (NFMUAE AND NIMUAE) : ',2I6,/,#GB
C    +       ' INPUT D.S. B                   (NFBE AND NIBE) : ',2I6,/,#GB
C    +       ' INPUT D.S. BDCL            (NFBDCL AND NIBDCL) : ',2I6,/,#GB
C    +       ' OUTPUT D.S. B                  (NFBS AND NIBS) : ',2I6/) #GB
C 110 FORMAT(/' %% ERROR DRGAPC : NFBE=',I5,' NFBS=',I5,                #GB
C    +' NFMUAE=',I5,'.THESE 3 VALUES MUST BE  >= 0'/)                   #GB
C 120 FORMAT(/' %% ERROR DRGAPC : D.D. MUA MUST HAVE 1 BLOCK'/)         #GB
C 130 FORMAT(/' %% ERROR DRGAPC : MUA NOT GENERATED BY GAUSS OR CROUT'/)#GB
C 140 FORMAT(/' %% ERROR DRGAPC : NCODST=',I5,' INSTEAD OF =< 0'/)      #GB
C 150 FORMAT(/' %% ERROR DRGAPC : FOR BACK-SUBST. ONLY NIVEAU = 0',     #GB
C    +         ' THE LEVELS OF D.S. B =',I6,' AND BS = ',I6,            #GB
C    +        ' MUST BE EQUAL')                                         #GB
C1000 FORMAT(' ** SOLUTION EXECUTION TIME',T45,D15.6,' SECONDES **')    #GB
C
  100 FORMAT(1X,78('&')/' MODULE DRGAPC : ',20A4/1X,78('&'))            #F
  200 FORMAT(1X,78('&')/' FIN DU MODULE DRGAPC  '/1X,78('&'))           #F
  101 FORMAT(/' PROCESSING OPTION                     (NIVEAU) : ',I6/  #F
     +        ' PRESENCE DE CONDITIONS LIMITES EN R.L. (NCLRL) : ',I6/  #F
     +        ' SDE NDL1                    (NFNDL1 ET NINDL1) : ',2I6/ #F
     +        ' SDE MUA                     (NFMUAE ET NIMUAE) : ',2I6/ #F
     +        ' SDE B                       (NFBE   ET NIBE  ) : ',2I6/ #F
     +        ' SDE BDCL                    (NFBDCL ET NIBDCL) : ',2I6/ #F
     +        ' SDS B                       (NFBS   ET NIBS  ) : ',2I6/)#F
  110 FORMAT(/' %% ERREUR DRGAPC : NFBE=',I5,' NFBS=',I5,               #F
     +' NFMUAE=',I5,'.CES 3 VALEURS DOIVENT ETRE >= 0'/)                #F
  120 FORMAT(/' %% ERREUR DRGAPC : LA S.D MUA DOIT AVOIR 1 SEUL BLOC'/) #F
  130 FORMAT(/' %% ERREUR DRGAPC : MUA NON ISSUE DE GAUSS OU CROUT'/)   #F
  140 FORMAT(/' %% ERREUR DRGAPC : NCODST=',I5,' AU LIEU DE =< 0'/)     #F
  150 FORMAT(/' %% ERREUR DRGAPC : POUR UNE REMONTEE SEULE NIVEAU = 0', #F
     +         ' IL FAUT QUE LES NIVEAUX DES S.D B =',I6,' ET BS = ',I6,#F
     +        ' SOIENT EGAUX')                                          #F
 1000 FORMAT(' ** TEMPS CALCUL RESOLUTION',T45,D15.6,' SECONDES **')    #F

C
      END                                                               

