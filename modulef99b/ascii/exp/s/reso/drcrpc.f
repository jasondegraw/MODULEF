      SUBROUTINE DRCRPC(M,NIVEAU,NCLRL,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFBE,NIBE,NFBDCL,NIBDCL,NFBS,NIBS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : DESCENTE ET OU REMONTEE D UN SYSTEME LINEAIRE
C   ---   DONT LA MATRICE A PROFIL EN MEMOIRE CENTRALE EST FACTORISEE
C         SOUS LA FORME A = L * D * TL
C         L TRIANGULAIRE INFERIEURE A DIAGONALE UNITE
C         D DIAGONALE
C         B(NDSM,NTDL) NDSM SECONDS MEMBRES OU CAS DE CHARGES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D ENTREE:
C   --------------------
C   M      : SUPER-TABLEAU DE TRAVAIL
C   NIVEAU : 0 CALCUL DE TL * X=B      REMONTEE SEULE
C                                      SI NIBE NON EGAL NIBS => ERREUR
C            1           L * X=B       DESCENTE SEULE
C            2           L * D * X=B   DESCENTE + PRODUIT DIAGONAL
C            3           L * D * TL * X = B
C            4           D * TL * X = B
C                                      SI NIBE NON EGAL NIBS => ERREUR
C   NCLRL  : NOMBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C   NF(NI)SD : FICHIER ET NIVEAU DES SD NDL1 MUA B BDCL B
C   BDCL EST UTILE SI NCLRL NON NUL
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  :  TECHSONIC      TEL 93 74 94 71 
C   D'APRES      :  A.PERRONNET LAN189 PARIS  NOVEMBRE 1979
C  ..................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DIMENSION M(*),NZMUA(19),NZB(16)
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU  ,IAMU  ,LMU  ,NA   ,IAA   ,LA
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB ,IAB,LB
      COMMON/ALBDCL/NZBDCL(22)
      EQUIVALENCE (NEMUA,NZMUA(1)),(NEB,NZB(1))
C
      KTITRE = KINFO ('TITRE')
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO ('I')
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KTITRE
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,110) NIVEAU,NCLRL,NFNDL1,NINDL1,
     +                    NFMUA,NIMUA,NFBE,NIBE,NFBDCL,NIBDCL,NFBS,NIBS
C
C     RESTAURATION DE LA S.D.E. MUA
C     -----------------------------
      IF ( NFMUA.LT.0 .OR. NFBE.LT.0 .OR. NFBS.LT.0) THEN
         WRITE (IMPRIM,120) NFBE,NFBS,NFMUA
        CALL ARRET(120) 
      END IF
C
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      IF ( NFMUA .GT. 0 ) READ(NFMUA) LE,(M(IAA-1+I),I=1,LE)
      IF ( M(IAMUA2+1) .NE. 1) THEN
         WRITE (IMPRIM,130)
         CALL ARRET(130) 
      END IF
C
C     RESTAURATION DE LA S.D.E. B
C     ---------------------------
      CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
      IF ( NFBE .GT. 0 ) READ(NFBE) LE,(M(IAB-1+I),I=1,LE)
      IF ( M(IAMUA0+30) .LT. 3 ) THEN
         WRITE (IMPRIM,140)
         CALL ARRET(140) 
      END IF
C
      M(IAB0+30) = M(IAB0+30) + 1
      ND  = M(IAMUA2+8)
      IF ( NCLRL .GT. 0 ) THEN
C
C     EXISTENCE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C     -----------------------------------------------------
         CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +               LE,I)
      END IF
C
      NOE1 = M(IAMUA2+9) + 1
      NTYB = M(IAB2)
      CALL TYPMOT(NTYB,NBREMO)
      NDSM = M(IAB2+2)
C
C     RESTAURATION DE LA S.D.E NDL1
C     -----------------------------
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     LES NIVEAUX DES S.D B SONT ILS EGAUX?
C     -------------------------------------
      IB0 = IAB
      IF ( NIBE .NE. NIBS ) THEN
C
C     EN VUE DE LA SAUVEGARDE
C     -----------------------
         CALL COPISD(M,'B   ',4,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
         CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
         LB = NTDL*NDSM*NBREMO
         CALL READRE(NTYB,CHAR4(NB),IAB,LB,M,LE)
      ELSE
         NCBS = NCBE
         ICBS = ICBE
      END IF
C
C     TRAITEMENT SUIVANT LE CODE DE STOCKAGE DU PROFIL DE A
C     -----------------------------------------------------
      NCODST = M(IAMUA2+5)
C      NCODSB = M(IAB2+10)    OPTIM
C
      DEBUT = DINFO('CPU')
      IF ( NTYB .EQ. 2 ) THEN
C
         IF ( NCODST .LT. 0 ) THEN
C
C           TRAITEMENT   POUR    A NON SYMETRIQUE
C           -------------------------------------
            WRITE (IMPRIM,150) NCODST
            CALL ARRET(150) 
         ELSE IF ( NCODST .EQ. 0 ) THEN
C
C           TRAITEMENT POUR  A DIAGONALE
C           ----------------------------
            CALL AXEBDR(NTDL,NDSM,M(IAA),M(IB0),M(IAB))
         ELSE IF ( NCODST .GT. 0 ) THEN
C
C           TRAITEMENT   POUR    A SYMETRIQUE
C           ---------------------------------
            CALL DRCR1R(M(IAMU),M(IAA),M(IB0),NTDL,NDSM,NIVEAU, M(IAB))
         END IF
      ELSE IF ( NTYB .EQ. 5 ) THEN
        IF ( NCODST .LT. 0 ) THEN
C
C           TRAITEMENT   POUR    A NON SYMETRIQUE
C           -------------------------------------
            WRITE (IMPRIM,150) NCODST
            CALL ARRET(150) 
         ELSE IF ( NCODST .EQ. 0 ) THEN
C
C           TRAITEMENT POUR  A DIAGONALE
C           ----------------------------
            CALL AXEBDD(NTDL,NDSM,M(IAA),M(IB0),M(IAB))
         ELSE IF ( NCODST .GT. 0 ) THEN
C
C           TRAITEMENT   POUR    A SYMETRIQUE
C           ---------------------------------
            CALL DRCR1D(M(IAMU),M(IAA),M(IB0),NTDL,NDSM,NIVEAU, M(IAB))
C
         END IF
      ELSE IF ( NTYB .EQ. 6 ) THEN
        IF ( NCODST .LT. 0 ) THEN
C
C           TRAITEMENT   POUR    A NON SYMETRIQUE
C           -------------------------------------
            WRITE (IMPRIM,150) NCODST
            CALL ARRET(150) 
         ELSE IF ( NCODST .EQ. 0 ) THEN
C
C           TRAITEMENT POUR  A DIAGONALE
C           ----------------------------
            CALL AXEBDC(NTDL,NDSM,M(IAA),M(IB0),M(IAB))
         ELSE IF ( NCODST .GT. 0 ) THEN
C
C           TRAITEMENT   POUR    A SYMETRIQUE
C           ---------------------------------
            CALL DRCR1C(M(IAMU),M(IAA),M(IB0),NTDL,NDSM,NIVEAU, M(IAB))
C
         END IF
      END IF
      FIN = DINFO('CPU')
      TEMPS=FIN-DEBUT
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1234) TEMPS
C
C      RETOUR AUX DEGRES DE LIBERTE INITIAUX AVANT C.L EN REL LINEAIRE
C      ---------------------------------------------------------------
      IF ( NCLRL .GT. 0 ) THEN
         IF ( NTYB .EQ. 2 ) THEN
            CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB),NZBDCL(2))
         ELSE IF (NTYB .EQ. 5) THEN
            CALL RADLID(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB),NZBDCL(2))
         ELSE IF ( NTYB.EQ.6 ) THEN
            CALL RADLIC(M,M,NFBDCL,NCLRL,NDSM,M(IAB),NZBDCL(2))
         ELSE
             WRITE(IMPRIM,155)
             CALL ARRET(155)
         END IF
      END IF
C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      IF ( NFBS .GT. 0 ) THEN
         LE = NDSM*NTDL*NBREMO
         WRITE(NFBS) LE,(M(IAB-1+I),I=1,LE)
         NEB = NEB + 1
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,160)
C
C 100 FORMAT(1X,78('&')/' MODULE DRCRPC : ',20A4)                       #GB
C 110 FORMAT(' PROCESSING OPTION                     (NIVEAU) : ',I6,/, #GB
C    +       ' PRESENCE OF BOUNDARY CONDITIONS IN L.R. (NCLRL) : ',I6,/,#GB
C    +       ' INPUT D.S. NDL1            (NFNDL1 AND NINDL1) : ',2I6,/,#GB
C    +       ' INPUT D.S. MUA             (NFMUAE AND NIMUAE) : ',2I6,/,#GB
C    +       ' INPUT D.S. B                   (NFBE AND NIBE) : ',2I6,/,#GB
C    +       ' INPUT D.S. BDCL            (NFBDCL AND NIBDCL) : ',2I6,/,#GB
C    +       ' OUTPUT D.S. B                  (NFBS AND NIBS) : ',2I6/) #GB
C 120 FORMAT(/' %% ERROR DRCHPC : NFBE ',I6,' NFBS ',I6,                #GB
C    +        ' NFMUAE ',I6,/,20X,' THESE 3 VALUES MUST BE >= 0',/)     #GB
C 130 FORMAT(/' %% ERROR DRCHPC : THE MATRIX IS PAGED THOUGH NFMUA      #GB
C    +E IS ',I6,/)                                                      #GB
C 140 FORMAT(/' %% ERROR DRCHPC : THE INPUT D.S. MUA IS NOT GENERATED BY#GB
C    + CROUT',/)                                                        #GB
C 150 FORMAT(/' %% ERROR DRCHPC : STORAGE CODE OF THE MATRIX ',I6)      #GB

C 155 FORMAT(/' %% ERROR DRCRPC :LINEAR RELATIONS NOT IMPLEMENTED')     #GB
C 160 FORMAT(1X,78('&')/' END OF  MODULE DRCRPC  ',/,1X,78('&'))        #GB
C1234 FORMAT(' ** RESOLUTION EXECUTION TIME ',T45,D15.6,' S **')        #GB
C
  100 FORMAT(1X,78('&')/' MODULE DRCRPC : ',20A4/1X,78('&'),/)          #F
  110 FORMAT(' OPTION DE TRAITEMENT                  (NIVEAU) : ',I6,/, #F
     +       ' PRESENCE DE CONDITIONS LIMITES EN R.L. (NCLRL) : ',I6,/, #F
     +       ' S.D.E NDL1                  (NFNDL1 ET NINDL1) : ',2I6,/,#F
     +       ' S.D.E. MUA                  (NFMUAE ET NIMUAE) : ',2I6,/,#F
     +       ' S.D.E. B                        (NFBE ET NIBE) : ',2I6,/,#F
     +       ' S.D.E. BDCL                 (NFBDCL ET NIBDCL) : ',2I6,/,#F
     +       ' S.D.S. B                        (NFBS ET NIBS) : ',2I6/) #F
  120 FORMAT(/' %% ERREUR DRCRPC : NFBE ',I6,' NFBS ',I6,               #F
     +        ' NFMUAE ',I6,/,20X,' CES 3 VALEURS DOIVENT ETRE >= 0',/) #F
  130 FORMAT(/' %% ERREUR DRCRPC : LA MATRICE EST PAGINEE BIEN QUE NFMUA#F
     +E SOIT ',I6,/)                                                    #F
  140 FORMAT(/' %% ERREUR DRCRPC : LA S.D.E MUA N''EST PAS ISSUE DE',   #F
     +' CROUT'/)                                                        #F
  150 FORMAT(/' %% ERREUR DRCRPC : CODE DE STOCKAGE DE LA MATRICE ',I6) #F
  155 FORMAT(/' %% ERREUR DRCRPC :RELATIONS LINEAIRES NON IMPLEMENTEES')#F
  160 FORMAT(1X,78('&')/' FIN DU MODULE DRCRPC  ',/,1X,78('&'))         #F
 1234 FORMAT(' ** TEMPS CALCUL RESOLUTION ',T45,D15.6,' S **')          #F
      END
