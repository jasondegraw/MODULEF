      SUBROUTINE GAUSPC(M,EPS,NENTRE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                 NFMUAS,NIMUAS,NRETOU)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FACTORISATION A = L * U    L TRIANGULAIRE INFERIEURE
C  ---                              U TRIANGULAIRE SUPERIEURE
C  L EST A DIAGONALE UNITE
C  NOMBRE DIFFERENT OU NON DE DEGRES DE LIBERTE EN CHAQUE POINT
C  A MATRICE NUMEROTEE DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE
C  MU(I+1) ADRESSE DU I-EME COEFFICIENT DIAGONAL
C           . 1 . 3 . 7 .   .
C           . 2 . 4 . 8 . 12.
C           . 5 . 6 . 9 . 13.
C           .   . 10. 11. 14.   MU(1)=0 , MU(5)=14
C
C  TOUS LES TABLEAUX RESIDENT SIMULTANEMENT DANS LE SUPER TABLEAU (MC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  EPS    : PRECISION DU MOT MEMOIRE
C  ND     : NOMBRE COMMUN DE D.L A TOUS LES NOEUDS , 0 SINON
C  NF(NI)SD : SUPPORT ET NIVEAU DES SD NDL1 MUA ( E ET S ) ( NF >= 0 )
C  NENTRE : 0 => RETOUR AU PROGRAMME APPELANT SI UN PIVOT < EPS
C           1 => LES CALCULS CONTINUENT MEME SI UN PIVOT < EPS
C  PARAMETRES DE SORTIE :
C  --------------------
C  NRETOU : 0 EN SORTIE SI AUCUN PIVOT EN VALEUR ABSOLUE < EPS
C           1    ''        UN PIVOT EN VALEUR ABSOLUE < EPS
C  EN FAIT LE TEST SUR LE PIVOT EST RELATIF   ABS(A-SA)/A
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: A.PERRONNET LAN189 PARIS   NOVEMBRE 1979
C  ..................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DIMENSION M(*),NZMUA(19)
      DOUBLE PRECISION TEMPS,DEBUT,FIN,DINFO
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU,IAMU,LMU,NA,IAA,LA
      EQUIVALENCE (NEMUA,NZMUA(1))
C
      KTITRE = KINFO ('TITRE')
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO ('I')
C
C
C     IMPRESSION DU TITRE ET DES PARAMETRES
C     -------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,101) EPS,NENTRE,NFNDL1,NINDL1,
     +                    NFMUA,NIMUA,NFMUAS,NIMUAS
C
C     RESTAURATION DE LA S.D.E. MUA
C     -----------------------------
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      IF ( NFMUA .GT. 0 ) THEN
         READ(NFMUA) LE,(M(IAA-1+I),I=1,LE)
         NEMUA = NEMUA + 1
      END IF
C
C     TEST : EXISTE-T-IL UN SEUL BLOC ?
C     ---------------------------------
      IF ( M(IAMUA2+1) .NE. 1 ) THEN
         WRITE (IMPRIM,110)
         STOP
      END IF
C
      NOE1   = M(IAMUA2+9) + 1
      NTY    = M(IAMUA2)
      CALL TYPMOT(NTY,NBREMO)
      NCODST = M(IAMUA2+5)
      IF ( NCODST .EQ. 0 ) THEN
C
C     LA MATRICE EST DIAGONALE
C     ------------------------
         WRITE (IMPRIM,120)
         RETURN
      END IF
      ND    = M(IAMUA2+8)
C
C     RESTAURATION DE LA S.D.E NDL1
C     -----------------------------
      NTDL=LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     LES NIVEAUX NIMUA ET NIMUAS SONT IDENTIQUES?
C     --------------------------------------------
      IA0=IAA
      IF ( NIMUA .NE. NIMUAS ) THEN
C
C        NON.COPIE DES 5-ERS TABLEAUX DE NIMUA DANS NIMUAS
C        -------------------------------------------------
         CALL COPISD(M,'MUA ',5,NIMUA,NCMUA,ICMUA,NIMUAS,NCMUAS,ICMUAS)
         CALL INICSD(M,'MUA ',NIMUAS,NZMUA,19,NCMUAS,ICMUAS)
         LA=M(IAMU+NTDL)*NBREMO
         CALL READRE(NTY,CHAR4(NA),IAA,LA,M,LE)
      ELSE
         NCMUAS=NCMUA
         ICMUAS=ICMUA
      END IF
C
      IF ( NTY .EQ. 2 ) THEN
C
C        TRAITEMENT MATRICE NON SYMETRIQUE , D.L PAR D.L
C        -----------------------------------------------
      DEBUT = DINFO('CPU')
         CALL CRMC3R(M(IAMU),M(IA0),NTDL,EPS,NENTRE,IMPRE,M(IAA),NRETOU)
      FIN = DINFO('CPU')
      ELSE
      DEBUT = DINFO('CPU')
         CALL CRMC3D(M(IAMU),M(IA0),NTDL,EPS,NENTRE,IMPRE,M(IAA),NRETOU)
      FIN  = DINFO('CPU')
      END IF
      TEMPS=FIN-DEBUT
      WRITE (IMPRIM,1000) TEMPS                                         
      LMUA5 = M(IAMU+NTDL) * NBREMO
      WRITE (IMPRIM,1100) NTDL,LMUA5
      M(IAMUA0+30) = MAX(M(IAMUA0+30)+1,3)
C
C     SAUVEGARDE DE LA S.D.S. MUA
C     ----------------------------
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,NZMUA,19,NCMUAS,ICMUAS,
     +I)
      IF ( NFMUAS .GT. 0 ) THEN
         LE=M(IAMU+NTDL)*NBREMO
         NEMUA=NEMUA+1
         WRITE (NFMUAS) LE,(M(IAA+I-1),I=1,LE)
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
C
C 100 FORMAT(1X,78('&')/' MODULE GAUSPC : ',20A4/1X,78('&'))            #GB
C 200 FORMAT(1X,78('&')/' END OF MODULE GAUSPC '/1X,78('&'))            #GB
C 101 FORMAT(/' PRECISION                    (EPS) : ',G15.7/           #GB
C    +        ' RETURN OPTION             (NENTRE) : ',I6/              #GB
C    +        ' INPUT D.S. NDL1 (NFNDL1 AND NINDL1): ',2I6/             #GB
C    +        ' INPUT D.S. MUA  (NFMUAE AND NIMUAE): ',2I6/             #GB
C    +        ' OUTPUT D.S. MUA (NFMUAS AND NIMUAS): ',2I6/)            #GB
C 110 FORMAT(/' %% ERROR GAUSPC : 1 BLOCK ONLY IS ALLOWED '/)           #GB
C 120 FORMAT(/' ** WARNING GAUSPC : INPUT D.S. MUA IS DIAGONAL'/        #GB
C    +        '    NO  MODIFICATION')                                   #GB
C1100 FORMAT(' ** NUMBER OF UNKNOWS',T45,I15,'          **',/           #GB
C    S       ' ** SIZE OF ARRAY MUA5',T45,I15,'          **')           #GB
C1000 FORMAT(' ** FACTORISATION EXECUTION TIME',T45,D15.6,' S **')      #GB
C
  100 FORMAT(1X,78('&')/' MODULE GAUSPC : ',20A4/1X,78('&'))            #F
  200 FORMAT(1X,78('&')/' FIN DU MODULE GAUSPC '/1X,78('&'))            #F
  101 FORMAT(/' PRECISION DU MOT MEMOIRE  (EPS) : ',G15.7/              #F
     +        ' OPTION DE RETOUR       (NENTRE) : ',I6/                 #F
     +        ' SDE NDL1     (NFNDL1 ET NINDL1) : ',2I6/                #F
     +        ' SDE MUA      (NFMUAE ET NIMUAE) : ',2I6/                #F
     +        ' SDS MUA      (NFMUAS ET NIMUAS) : ',2I6/)               #F
  110 FORMAT(/' %% ERREUR GAUSPC : 1 SEUL BLOC EST PERMIS '/)           #F
  120 FORMAT(/' ** WARNING GAUSPC : LA S.D.E MUA EST DIAGONALE'/        #F
     +        '    AUCUNE MODIFICATION')                                #F
 1100 FORMAT(' ** NOMBRE D''INCONNUES',T45,I15,'          **',/         #F
     S       ' ** LONGUEUR DU TABLEAU MUA5',T45,I15,'          **')     #F
 1000 FORMAT(' ** TEMPS CALCUL FACTORISATION',T45,D15.6,' SECONDES **') #F
C
      END
