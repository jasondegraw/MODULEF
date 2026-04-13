      SUBROUTINE DRCHPC(M,NIVEAU,NCLRL,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFBE,NIBE,NFBDCL,NIBDCL,NFBS,NIBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESCENTE REMONTEE DE LA MATRICE ( FACTORISEE CHOLESKY )
C  ---   A = L * TL ( L TRIANGULAIRE INFERIEURE )
C        L , LA SOLUTION ET LE SECOND MEMBRE SONT TOUS EN M.C OU EN M.S
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  --------------------
C   M      : SUPER TABLEAU DE LM MOTS
C   NIVEAU :   0 CALCUL DE TL * X = B  REMONTEE SEULE
C              1            L * X = B  DESCENTE SEULE
C            > 1            L * TL * X = B
C   NCLRL  : NBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C   NFNDL1 : VAUT 0 SI TOUS LES NOEUDS ONT MEME NOMBRE NOMBRE DE D.L
C               SINON LE NUMERO DU FICHIER DE LA S D NDL1
C   NINDL1 : NIVEAU DE LA S.D.E NDL1
C   NF(NI)MUA  : NUMERO DE FICHIER ET NIVEAU DE LA S.D.E. MUA
C   NF(NI)BE   : NUMERO DE FICHIER ET NIVEAU DE LA S.D.E. B
C   NFBDCL : 0 SI PAS DE C.L EN RELATION LINEAIRE
C            NUMERO DE FICHIER DE LA S.D.E. BDCL
C   NIBDCL : NIVEAU DE LA S.D.E BDCL
C   NF(NI)BS   : NUMERO DE FICHIER ET NIVEAU DE LA S.D.S.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS   NOVEMBRE 1979
C  PROGRAMMEUR : TECHSONIC     1993    RAJOUT DES COMPLEXES
C  ...................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DIMENSION M(*),NZMUA(19),NZB(16),NZBDCL(22)
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
C
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU  ,IAMU  ,LMU  ,NA   ,IAA   ,LA
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB ,IAB,LB
      COMMON/ALBDCL/NEBDCL,NBCL0,IABCL0,LBCL0,NBCL1,IABCL1,LBCL1,
     +                     NBCL2,IABCL2,LBCL2,NBCL3,IABCL3,LBCL3,
     +                     NBCL4,IABCL4,LBCL4,NBCL5,IABCL5,LBCL5,
     +                     NBCL6,IABCL6,LBCL6
      EQUIVALENCE (NEMUA,NZMUA(1)),(NEB,NZB(1)),(NEBDCL,NZBDCL(1))
C
      KTITRE = KINFO ('TITRE')
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO ('I')
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NIVEAU,NCLRL,NFNDL1,NINDL1,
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
      NBLOCA = M(IAMUA2+1)
      IF ( NBLOCA .NE. 1 ) THEN
         WRITE (IMPRIM,130) NFMUA
         CALL ARRET(130) 
      END IF
C
      NCODST = M(IAMUA2+5)
      IF ( NFMUA.GT.0 ) READ(NFMUA) LE,(M(IAA-1+I),I=1,LE)
C
C     RESTAURATION DE LA S.D.E. B
C     ---------------------------
      CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
      IF ( NFBE.GT.0 ) READ(NFBE) LE,(M(IAB-1+I),I=1,LE)
C      NBLOCB = M(IAB2+5)    OPTIM
C
      IF ( M(IAMUA0+30) .LT. 3 .AND. NCODST.NE.0) THEN
         WRITE (IMPRIM,140)
         CALL ARRET(140) 
      END IF
C
C     MISES A JOUR DES NUMEROS D ETAT DES S.D MUA ET B
C     ----------------------------------------
      M(IAB0+30) = M(IAB0+30)+1
      ND  = M(IAMUA2+8)
C
      IF ( NCLRL .NE. 0 )
     +CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,LE,I)
C
C     EXISTENCE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C     -----------------------------------------------------
      NOE1 = M(IAMUA2+9) + 1
      NTYB = M(IAB2)
      CALL TYPMOT(NTYB,NBREMO)
      NDSM = M(IAB2+2)
C
C     RESTAURATION DE LA S.D.E NDL1
C     -----------------------------
      NTDL=LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     LES NIVEAUX DES S.D B SONT ILS EGAUX?
C     -------------------------------------
      IB0 = IAB
      IF ( NIBE .NE. NIBS ) THEN
C
C     NON.COPIE DES 4-ERS TABLEAUX DU NIVEAU NIBE DANS NIBS
C     -----------------------------------------------------
         CALL COPISD(M,'B   ',4,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
         CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
         LB = NTDL*NDSM*NBREMO
         CALL READRE(M(IAB2),CHAR4(NB),IAB,LB,M,I)
                           ELSE
         NCBS = NCBE
         ICBS = ICBE
      END IF
C
      IF ( NCODST .LT. 0 ) THEN
         WRITE (IMPRIM,170) NCODST
         CALL ARRET(170) 
      END IF
C
C     TRAITEMENT PAR D.L
C     ------------------
      IF ( NTYB .EQ. 2 ) THEN
         DEBUT = DINFO('CPU')
         CALL DRCH1R(M(IAMU),M(IAA),M(IB0),NTDL,NDSM,NIVEAU,M(IAB))
         FIN = DINFO('CPU')
         TEMPS=FIN-DEBUT
      ELSE IF ( NTYB .EQ. 5 ) THEN
         DEBUT = DINFO('CPU')
         CALL DRCH1D(M(IAMU),M(IAA),M(IB0),NTDL,NDSM,NIVEAU,M(IAB))
         FIN = DINFO('CPU')
         TEMPS=FIN-DEBUT
      ELSE IF ( NTYB .EQ. 6 ) THEN
         DEBUT = DINFO('CPU')
         CALL DRCH1C(M(IAMU),M(IAA),M(IB0),NTDL,NDSM,NIVEAU,M(IAB))
         FIN = DINFO('CPU')
         TEMPS=FIN-DEBUT
      ELSE
         WRITE(IMPRIM,190) NTYB
         CALL ARRET(190)
      END IF
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1234) TEMPS
C
C     RETOUR AUX DEGRES DE LIBERTE INITIAUX AVANT C.L EN REL LINEAIRE
C     ---------------------------------------------------------------
      IF ( NCLRL .GT. 0 ) THEN
         IF ( NTYB .EQ. 2 ) THEN
            CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB),NZBDCL(2))
         ELSE IF ( NTYB .EQ. 5 ) THEN
            CALL RADLID(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB),NZBDCL(2))
         ELSE IF ( NTYB .EQ. 6 ) THEN
            CALL RADLIC(M,M,NFBDCL,NCLRL,NDSM,M(IAB),NZBDCL(2))
         ELSE
            WRITE(IMPRIM,200) NTYB
            CALL ARRET(200)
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
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,180)
C
C 100 FORMAT(1X,78('&')/' MODULE DRCHPC : ',20A4)                       #GB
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
C 140 FORMAT(/' %% ERROR DRCHPC : THE INPUT D.S. MUA IS NOT',           #GB
C    + ' FACTORISED',/)                                                 #GB
C 150 FORMAT(/' %% ERROR DRCHPC : STORAGE CODE OF THE MATRIX ',I6,      #GB
C    +' THAT OF THE RHS VECTOR ',I6,/,                                  #GB
C    +20X,' THESE 2 NUMBERS MUST BE EQUAL IN ABSOLUTE VALUE'/)          #GB
C 160 FORMAT(/' %% ERROR DRCHPC : THE SUPER ARRAY M OF',I12,            #GB
C    +' WORDS IS INSUFFICIENT'/)                                        #GB
C 170 FORMAT(/' %% ERROR DRCHPC : MATRIX NON-SYMMETRIC (NCODST)',I6/)   #GB
C 180 FORMAT(' END OF MODULE DRCHPC  ',/,1X,78('&'))                    #GB
C 190 FORMAT(/' %% ERROR DRCHPC : MATRIX TYPE ',I2,' NON AVAILABLE'/)   #GB
C 200 FORMAT(/' %% ERROR DRCHPC : BOUNDARY CONDITIONS IN L.R. NOT '/,   #GB
C    +        '                   AVAILABLE FOR TYPE ',I2/)             #GB
C1234 FORMAT(' ** RESOLUTION EXECUTION TIME ',T45,D15.6,' S **')        #GB
C
  100 FORMAT(1X,78('&')/' MODULE DRCHPC : ',20A4)                       #F
  110 FORMAT(' OPTION DE TRAITEMENT                  (NIVEAU) : ',I6,/, #F
     +       ' PRESENCE DE CONDITIONS LIMITES EN R.L. (NCLRL) : ',I6,/, #F
     +       ' S.D.E NDL1                  (NFNDL1 ET NINDL1) : ',2I6,/,#F
     +       ' S.D.E. MUA                  (NFMUAE ET NIMUAE) : ',2I6,/,#F
     +       ' S.D.E. B                        (NFBE ET NIBE) : ',2I6,/,#F
     +       ' S.D.E. BDCL                 (NFBDCL ET NIBDCL) : ',2I6,/,#F
     +       ' S.D.S. B                        (NFBS ET NIBS) : ',2I6/) #F
  120 FORMAT(/' %% ERREUR DRCHPC : NFBE ',I6,' NFBS ',I6,               #F
     +        ' NFMUAE ',I6,/,20X,' CES 3 VALEURS DOIVENT ETRE >= 0',/) #F
  130 FORMAT(/' %% ERREUR DRCHPC : LA MATRICE EST PAGINEE BIEN QUE NFMUA#F
     +E SOIT ',I6,/)                                                    #F
  140 FORMAT(/' %% ERREUR DRCHPC : LA S.D.E MUA N''EST PAS FACTORISEE',/#F
     +)                                                                 #F
  150 FORMAT(/' %% ERREUR DRCHPC : CODE DE STOCKAGE DE LA MATRICE ',I6, #F
     +' CELUI DU SECOND MEMBRE ',I6,/,                                  #F
     +20X,' CES 2 NOMBRES DOIVENT ETRE EGAUX EN VALEUR ABSOLUE'/)       #F
  160 FORMAT(/' %% ERREUR DRCHPC : LE SUPER-TABLEAU M DE',I12,          #F
     +' MOTS EST INSUFFISANT'/)                                         #F
  170 FORMAT(/' %% ERREUR DRCHPC : MATRICE NON SYMETRIQUE (NCODST)',I6/)#F
  180 FORMAT(' FIN DU MODULE DRCHPC  ',/,1X,78('&'))                    #F
  190 FORMAT(/' %% ERREUR DRCHPC : MATRICE DE TYPE ',I2,' NON TRAITEE'/)#F
  200 FORMAT(/' %% ERREUR DRCHPC : RELATIONS LINEAIRES NON TRAITEES '/, #F
     +        '                    POUR LE TYPE ',I2/)                  #F
 1234 FORMAT(' ** TEMPS CALCUL RESOLUTION ',T45,D15.6,' S **')          #F
C
      END
