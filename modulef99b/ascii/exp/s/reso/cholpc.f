      SUBROUTINE CHOLPC(M,EPS,NENTRE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                 NFMUAS,NIMUAS,NRETOU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FACTORISATION DE CHOLESKY D'UNE MATRICE DEFINIE POSITIVE
C  ---   SYMETRIQUE STOCKEE SOUS FORME PROFIL .
C        LA MATRICE PEUT ETRE DIAGONALE .
C        A = L * TL OU L EST TRIANGULAIRE INFERIEURE ,
C          NUMEROTEE DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE
C        TOUS LES TABLEAUX RESIDENT EN M.C.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  --------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  EPS    : PRECISION DU MOT MEMOIRE
C  ND     : NOMBRE COMMUN DE D.L A TOUS LES NOEUDS , 0 SINON
C  NF(NI)NDL1 : INDICATEUR DE SUPPORT ET NIVEAU DE LA S.D.E NDL1
C  NF(NI)MUA  : INDICATEUR DE SUPPORT ET NIVEAU DE LA S.D.E MUA
C  NF(NI)MUAS : INDICATEUR DE SUPPORT ET NIVEAU DE LA S.D.S MUA
C  NENTRE : 0  => RETOUR AU PROGRAMME APPELANT SI UN PIVOT < EPS
C           1  => LES CALCULS CONTINUENT MEME SI UN PIVOT < EPS
C  PARAMETRES DE SORTIE :
C  --------------------
C  NRETOU : 0 SI AUCUN PIVOT < EPS  , 1 SINON  ( TEST RELATIF )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS  NOVEMBRE 1979
C                TECHSONIC    1993      RAJOUT DES COMPLEXES
C  ...................................................................
      CHARACTER*4 KTITRE*80,KINFO*80
      DIMENSION M(*),NZMUA(19)
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
C
      KTITRE = KINFO ('TITRE')
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO ('I')
C
C     IMPRESSION DU TITRE ET DES PARAMETRES D APPEL
C     ---------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) EPS,NENTRE,NFNDL1,NINDL1,
     +                    NFMUA,NIMUA,NFMUAS,NIMUAS
C
C     RESTAURATION DE LA S.D.E. MUA
C     -----------------------------
      IF ( NFMUA .LT. 0  .OR.  NFMUAS .LT. 0 ) THEN
         WRITE (IMPRIM,120) NFMUA,NFMUAS
         CALL ARRET(120) 
      END IF
C
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      IAMUA0 = NZMUA(3)
      IAMUA2 = NZMUA(9)
      IAMUA4 = NZMUA(15)
      IAMUA5 = NZMUA(18)
      LMUA5  = NZMUA(19)
C        
C
      IF ( NFMUA .GT. 0 ) THEN
         READ(NFMUA) LE,(M(IAMUA5-1+I),I=1,LE)
      END IF
C
C     TEST : EXISTE-T-IL UN SEUL BLOC ?
C     ---------------------------------
      NBLOC = M(IAMUA2+1)
      IF ( NBLOC .NE. 1 ) THEN
         WRITE (IMPRIM,130) NBLOC,NFMUA
         CALL ARRET(130) 
      END IF
C
      NOE1 = M(IAMUA2+9) + 1
      NTY  = M(IAMUA2)
      CALL TYPMOT(NTY,NBREMO)
      NCODST = M(IAMUA2+5)
      IF ( NCODST .LT. 0 ) THEN
         WRITE (IMPRIM,140) NCODST
         CALL ARRET(140) 
      END IF
C
C     INITIALISATION DE LA S.D.E NDL1
C     -------------------------------
      ND   = M(IAMUA2+8)
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     LES NIVEAUX SONT ILS EGAUX ?
C     ----------------------------
      IA0 = IAMUA5
      I   = LMUA5
      IF ( NIMUA .NE. NIMUAS ) THEN
C
C     NON.COPIE DES 5-ERS TABLEAUX DE LA S.D.E MUA DANS MUAS
C     ------------------------------------------------------
         CALL COPISD(M,'MUA ',6,NIMUA,NCMUA,ICMUA,NIMUAS,NCMUAS,ICMUAS)
         CALL INICSD(M,'MUA ',NIMUAS,NZMUA,19,NCMUAS,ICMUAS)
         IAMUA0 = NZMUA(3)
         IAMUA4 = NZMUA(15)
         IAMUA5 = NZMUA(18)
                               ELSE
         NCMUAS = NCMUA
         ICMUAS = ICMUA
      END IF
C
C     TRAITEMENT D.L PAR D.L
C     ----------------------
      IF ( NCODST .EQ. 0 ) M(IAMUA4+1) = NTDL
      IF (NTY .EQ. 2 ) THEN
      DEBUT = DINFO('CPU')
      CALL CHMC1R(M(IAMUA4),M(IA0),NTDL,EPS,NENTRE,IMPRE,
     1           M(IAMUA5),NRETOU)
      FIN = DINFO('CPU')
      TEMPS=FIN-DEBUT
                       ELSE IF (NTY .EQ. 5 ) THEN
      DEBUT = DINFO('CPU')
      CALL CHMC1D(M(IAMUA4),M(IA0),NTDL,EPS,NENTRE,IMPRE,
     1            M(IAMUA5),NRETOU)
      FIN = DINFO('CPU')
      TEMPS=FIN-DEBUT
                       ELSE IF (NTY .EQ. 6 ) THEN
      DEBUT = DINFO('CPU')
      CALL CHMC1C(M(IAMUA4),M(IA0),NTDL,EPS,NENTRE,IMPRE,
     1            M(IAMUA5),NRETOU)
      FIN = DINFO('CPU')
      TEMPS=FIN-DEBUT
                       ELSE
      WRITE(IMPRIM,160) NTY
      CALL ARRET(160)
      END IF
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1234) TEMPS
C
C     SAUVEGARDE DE LA S.D.S. MUA
C     ---------------------------
      M(IAMUA0+30) = MAX(3,M(IAMUA0+30)+1)
      CALL SDSAUV(M ,'MUA ',NFMUAS,NIMUAS,NZMUA,19,NCMUAS,ICMUAS,
     +                    I)
      IF ( NFMUAS .GT. 0 ) THEN
         LE = 1
         IF ( NCODST .GT. 0 ) LE = NTDL
         LE = M(IAMUA4+LE) * NBREMO
         WRITE(NFMUAS) LE,(M(IAMUA5-1+I),I=1,LE)
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE CHOLPC : ',20A4)                       #GB
C 110 FORMAT(/,' PRECISION                    (EPS) : ',G15.7,/,        #GB
C    +         ' RETURN OPTION             (NENTRE) :',I6,/,            #GB
C    +         ' INPUT D.S. NDL1 (NFNDL1 ET NINDL1) :',2I6,/,           #GB
C    +         ' INPUT D.S. MUA  (NFMUAE ET NIMUAE) :',2I6,/,           #GB
C    +         ' OUTPUT D.S. MUA (NFMUAS ET NIMUAS) :',2I6/)            #GB
C 120 FORMAT(/' %% ERROR CHOLPC : THE FILES NFMUAE ',I6,                #GB
C    +        ' AND NFMUAS ',I6,/,                                      #GB
C    +    20X,' MUST BOTH BE POSITIVE OR ZERO',/)                       #GB
C 130 FORMAT(/' %% ERROR CHOLPC : THERE ARE ',I6,                       #GB
C    +' PAGES OF THE MATRIX IN',                                        #GB
C    +' NFMUA ',I6,/,20X,'THERE MAY ONLY BE ONE PAGE',/)                #GB
C 140 FORMAT(/' %% ERROR CHOLPC :  THE MATRIX IS NOT SYMMETRIC          #GB
C    + (NCOSDT) :',I6/)                                                 #GB
C 150 FORMAT(' END OF MODULE CHOLPC ',/,1X,78('&'))                     #GB
C 160 FORMAT(/' %% ERROR CHOLPC : MATRIX TYPE # ',I2,' NOT ALLOWED'/)   #GB
C1234 FORMAT(' ** FACTORISATION EXECUTION TIME ',T45,D15.6,' S **')     #GB
C
  100 FORMAT(1X,78('&')/' MODULE CHOLPC : ',20A4)                       #F
  110 FORMAT(/,' PRECISION DU MOT MEMOIRE  (EPS) : ',G15.7,/,           #F
     +         ' OPTION DE RETOUR       (NENTRE) :',I6,/,               #F
     +         ' SDE NDL1     (NFNDL1 ET NINDL1) :',2I6,/,              #F
     +         ' SDE MUA      (NFMUAE ET NIMUAE) :',2I6,/,              #F
     +         ' SDS MUA      (NFMUAS ET NIMUAS) :',2I6/)               #F
  120 FORMAT(/' %% ERREUR CHOLPC : LES FICHIERS NFMUAE ',I6,            #F
     +        ' ET NFMUAS ',I6,/,                                       #F
     +    20X,' DOIVENT ETRE TOUS DEUX POSITIFS OU NULS)'/)             #F
  130 FORMAT(/' %% ERREUR CHOLPC : IL Y A ',I6,' PAGES DE LA MATRICE SUR#F
     + NFMUA ',I6,/,20X,'IL NE PEUT Y AVOIR Q''UNE SEULE PAGE'/)        #F
  140 FORMAT(/' %% ERREUR CHOLPC :  LA MATRICE N''EST PAS SYMETRIQUE    #F
     + (NCOSDT) :',I6/)                                                 #F
  150 FORMAT(' FIN DU MODULE CHOLPC ',/,1X,78('&'))                     #F
  160 FORMAT(/'  %% ERREUR CHOLPC : MATRICE DE TYPE ',I2,' NON PERMIS') #F
 1234 FORMAT(' ** TEMPS CALCUL FACTORISATION ',T45,D15.6,' S **')       #F
C
      END

