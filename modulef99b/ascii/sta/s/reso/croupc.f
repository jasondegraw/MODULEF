      SUBROUTINE CROUPC(M,EPS,NENTRE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                 NFMUAS,NIMUAS,NRETOU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : FACTORISATION A = L * D * TL L TRIANGULAIRE INFERIEURE
C   ---                                D DIAGONALE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   NOMBRE DIFFERENT OU NON DE DEGRES DE LIBERTE EN CHAQUE NOEUD
C   A MATRICE NUMEROTEE DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE
C   MU(I+1) ADRESSE DU I-EME COEFFICIENT DIAGONAL
C   SI A EST DIAGONALE AUCUN TRAITEMENT N'EST EFFECTUE
C
C   TOUS LES TABLEAUX RESIDENT SIMULTANEMENT DANS LE SUPER TABLEAU (MC)
C
C   PARAMETRES D ENTREE :
C   -------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  EPS    : PRECISION DU MOT MEMOIRE
C  ND     : NOMBRE COMMUN DE D.L A TOUS LES NOEUDS , 0 SINON
C  NF(NI)SD : NUMERO FICHIER ET NIVEAU DES S.D NDL1 , MUA
C  NENTRE : 0 => RETOUR AU PROGRAMME APPELANT SI UN PIVOT < EPS
C           1 => LES CALCULS CONTINUENT MEME SI UN PIVOT < EPS
C
C   PARAMETRES DE SORTIE :
C   --------------------
C  NRETOU : 0 EN SORTIE SI AUCUN PIVOT EN VALEUR ABSOLUE < EPS
C           1    ''        UN PIVOT EN VALEUR ABSOLUE < EPS
C  EN FAIT LE TEST SUR LE PIVOT EST RELATIF   ABS(A-SA)/A
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC         TEL : 93 74 94 71 
C  D'APRES : A.PERRONNET LAN189 PARIS  NOVEMBRE 1979
C  ...................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      DIMENSION M(*),NZMUA(19)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU  ,IAMU  ,LMU  ,NA   ,IAA   ,LA
      EQUIVALENCE (NEMUA,NZMUA(1))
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
C     RESTAURATION DE LA S.D.E. MUA
C     -----------------------------
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      IF ( NFMUA .NE. 0 ) THEN
         READ(NFMUA) LE,(M(IAA-1+I),I=1,LE)
         NEMUA = NEMUA + 1
      END IF
C
C     TEST : EXISTE-T-IL UN SEUL BLOC ?
C     ---------------------------------
      IF ( M(IAMUA2+1) .NE. 1 ) THEN
         WRITE (IMPRIM,130)
         CALL ARRET(130) 
      END IF
C
      NOE1 = M(IAMUA2+9) + 1
      NTY  = M(IAMUA2)
      CALL TYPMOT(NTY,NBREMO)
      NCODST = M(IAMUA2+5)
C     ------ MATRICE DIAGONALE ?  ------
      IF ( NCODST .EQ. 0 ) THEN
         WRITE (IMPRIM,140)
         RETURN
      END IF
      ND   = M(IAMUA2+8)
C
C     RESTAURATION DE LA S.D.E NDL1
C     -----------------------------
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     EN VUE DE LA SAUVEGARDE
C     -----------------------
      IA0  = IAA
      IF ( NIMUA .NE. NIMUAS ) THEN
          CALL COPISD(M,'MUA ',5,NIMUA,NCMUA,ICMUA,NIMUAS,NCMUAS,ICMUAS)
          CALL INICSD(M,'MUA ',NIMUAS,NZMUA,19,NCMUAS,ICMUAS)
          LA = M(IAMU+NTDL) * NBREMO
          CALL READRE(NTY,CHAR4(NA),IAA,LA,M,LE)
       ELSE
          NCMUAS = NCMUA
          ICMUAS = ICMUA
       END IF
C
C     APPEL DE L ALGORITHME A = L * D * TL
C     ------------------------------------
      DEBUT = DINFO('CPU')
      IF ( NTY .EQ. 2 ) THEN
         CALL CRMC1R(M(IAMU),M(IA0),NTDL,EPS,NENTRE,IMPRE,M(IAA),NRETOU)
      ELSE IF ( NTY .EQ. 5 ) THEN
         CALL CRMC1D(M(IAMU),M(IA0),NTDL,EPS,NENTRE,IMPRE,M(IAA),NRETOU)
      ELSE IF ( NTY .EQ. 6 ) THEN
         CALL CRMC1C(M(IAMU),M(IA0),NTDL,EPS,NENTRE,IMPRE,M(IAA),NRETOU)
      ELSE
         WRITE(IMPRIM,145)
         CALL ARRET(145)
      END IF
      FIN = DINFO('CPU')
      TEMPS=FIN-DEBUT
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1234) TEMPS
      M(IAMUA0+30) = MAX(3,M(IAMUA0+30)+1)
C
C     SAUVEGARDE DE LA S.D.S. MUA
C     ----------------------------
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,NZMUA,19,NCMUAS,ICMUAS,
     +            I)
      IF ( NFMUAS .NE. 0 ) THEN
         LE = M(IAMU+NTDL) * NBREMO
         NEMUA = NEMUA + 1
         WRITE(NFMUAS) LE,(M(IAA-1+I),I=1,LE)
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE CROUPC : ',20A4/1X,78('&'))            #GB
C 110 FORMAT(/,' PRECISION OF MEMORY WORD  (EPS) : ',G15.7,/,           #GB
C    +         ' RETURN OPTION          (NENTRE) :',I6,/,               #GB
C    +         ' IDS NDL1    (NFNDL1 AND NINDL1) :',2I6,/,              #GB
C    +         ' IDS MUA     (NFMUAE AND NIMUAE) :',2I6,/,              #GB
C    +         ' IDS MUA     (NFMUAS AND NIMUAS) :',2I6/)               #GB
C 120 FORMAT(/' %% ERROR CROUPC : FILES NFMUAE ',I6,                    #GB
C    +        ' AND NFMUAS ',I6,/,                                      #GB
C    +    20X,' MUST BOTH BE POSITIVE OR ZERO)'/)                       #GB
C 130 FORMAT(/' %% ERROR CROUPC : THERE ARE ',I6,' PAGES OF THE MATRIX  #GB
C    + IN NFMUA ',I6,/,20X,'THERE CAN ONLY BE ONE SINGLE PAGE'/)        #GB
C 140 FORMAT(/' ** WARNING CROUPC :  THE MATRIX IS DIAGONAL, NO',       #GB
C    +' MODIFICATION : MUAS NOT CREATED ')                              #GB
C 145 FORMAT(/' %% ERROR CROUPC :  TYPE NOT YET IMPLEMENTED ')          #GB
C 150 FORMAT(1X,78('&')/' END OF MODULE CROUPC '/1X,78('&'))            #GB

C1234 FORMAT(' ** FACTORISATION EXECUTION TIME ',T45,D15.6,' S **')     #GB
C
  100 FORMAT(1X,78('&')/' MODULE CROUPC : ',20A4/1X,78('&'))            #F
  110 FORMAT(/,' PRECISION DU MOT MEMOIRE  (EPS) : ',G15.7,/,           #F
     +         ' OPTION DE RETOUR       (NENTRE) :',I6,/,               #F
     +         ' SDE NDL1     (NFNDL1 ET NINDL1) :',2I6,/,              #F
     +         ' SDE MUA      (NFMUAE ET NIMUAE) :',2I6,/,              #F
     +         ' SDS MUA      (NFMUAS ET NIMUAS) :',2I6/)               #F
  120 FORMAT(/' %% ERREUR CROUPC : LES FICHIERS NFMUAE ',I6,            #F
     +        ' ET NFMUAS ',I6,/,                                       #F
     +    20X,' DOIVENT ETRE TOUS DEUX POSITIFS OU NULS)'/)             #F
  130 FORMAT(/' %% ERREUR CROUPC : IL Y A ',I6,' PAGES DE LA MATRICE SUR#F
     + NFMUA ',I6,/,20X,'IL NE PEUT Y AVOIR Q''UNE SEULE PAGE'/)        #F
  140 FORMAT(/' ** WARNING CROUPC :  LA MATRICE EST DIAGONALE , PAS',   #F
     +' DE MODIFICATION : MUAS NON CREE ')                              #F
  145 FORMAT(/' %% ERREUR CROUPC :  TYPE NON IMPLEMENTE ')              #F
  150 FORMAT(1X,78('&')/' FIN DU MODULE CROUPC '/1X,78('&'))            #F
 1234 FORMAT(' ** TEMPS CALCUL FACTORISATION ',T45,D15.6,' S **')       #F
C
      END
