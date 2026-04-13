      SUBROUTINE DRCHPS(M,NIVEAU,NCLRL,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFBE,NIBE,NFBDCL,NIBDCL,NFBS,NIBS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT:
C   ----
C   DESCENTE ET REMONTEE DE LA MATRICE DE CHOLESKY PAR LE PROFIL A*X=B
C   A EST DEJA FACTORISEE EN L TELLE QUE A = L * TL
C   L TRIANGULAIRE INFERIEURE
C   B(NDSM,NTDL) NDSM SECONDS MEMBRES OU CAS DE CHARGES
C   L,X,B SONT SUR MEMOIRE SECONDAIRE EN ACCES DIRECT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D ENTREE:
C   --------------------
C   M      : SUPER TABLEAU DE LM MOTS
C   NIVEAU : 0 CALCUL DE TL * X = B  REMONTEE SEULE
C            1            L * X = B  DESCENTE SEULE
C           >1            L * TL * X = B
C   NCLRL  : NBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C   NFNDL1 : VAUT 0 SI TOUS LES NOEUDS ONT MEME NOMBRE ND DE D.L
C               SINON LE NUMERO DU FICHIER DE LA S D NDL1 (>=0)
C   NINDL1 : NIVEAU DE LA S.D.E NDL1
C   NFMUA  : NO FICHIER DE LA S.D.E. MUA (<0)
C   NIMUA  : NIVEAU DE LA S.D.E MUA
C   NFBE    : NO FICHIER DE LA S.D.E. B (<0)
C   NIBE   : NIVEAU DE LA S.D.E B
C   NFBDCL : 0 SI PAS DE C.L EN RELATION LINEAIRE
C            NO FICHIER DE LA S.D.E. BDCL
C   NIBDCL : NIVEAU DE LA S.D.E BDCL
C   NFBS   : NO FICHIER DE LA S.D.S. B (<0)
C   NIBS   : NIVEAU DE LA S.D.S B
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS   NOVEMBRE 1979
C ......................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      DIMENSION M(*),NZMUA(19),NZB(16),NZBDCL(22)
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
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,110) NIVEAU,NCLRL,NFNDL1,NINDL1,
     +                    NFMUA,NIMUA,NFBE,NIBE,NFBDCL,NIBDCL,NFBS,NIBS
C
C     RESTAURATION DE LA S.D.E. MUA
C     -----------------------------
      IF ( NFMUA.GE.0 .OR. NFBE.GE.0 .OR. NFBS.GE.0) THEN
         WRITE (IMPRIM,120) NFBE,NFBS,NFMUA
         STOP
      END IF
C
C     RESTAURATION DE LA S.D.E. MUA
C     -----------------------------
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      NBLOCA = M(IAMUA2+1)
      NCODST = M(IAMUA2+5)
      IF ( NCODST .LT. 0 ) THEN
         WRITE (IMPRIM,170) NCODST
         STOP
      END IF
C
      IPROT = 1
      CALL OUVDIR(-NFMUA,NBPAGA,LPAGA,I,IPROT,M)
C
C     RESTAURATION DE LA S.D.E. B
C     ---------------------------
      CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
      NBLOCB = M(IAB2+5)
C
      IF ( NCLRL .NE. 0 ) THEN
         WRITE (IMPRIM,130)
         STOP
      END IF
C
      IPROT = 0
      CALL OUVDIR(-NFBE,NPAGB,LPAGEB,I,IPROT,M)
C
      IF ( M(IAMUA0+30) .LT. 3 ) THEN
         WRITE (IMPRIM,140)
         STOP
      END IF
C
C     MISES A JOUR DES NUMEROS D ETAT DES S.D MUA ET B
C     ------------------------------------------------
      M(IAB0+30) = M(IAB0+30)+1
      ND   = M(IAMUA2+8)
      NOE1 = M(IAMUA2+9) + 1
      NTYB = M(IAB2)
      CALL TYPMOT(NTYB,NBREMO)
      NDSM = M(IAB2+2)
C
C     RESTAURATION DE LA S.D.E NDL1
C     -----------------------------
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C      NLB  = MIN(NTDL,LPAGEB/(NDSM*NBREMO))   OPTIM
C
C     LES NIVEAUX DES S.D B SONT ILS EGAUX?
C     -------------------------------------
C      IB0 = IAB    OPTIM
      IF ( NIBE .NE. NIBS ) THEN
         CALL COPISD(M,'B   ',4,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
         CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
         LB = LPAGEB
         CALL READRE(M(IAB2),CHAR4(NB),IAB,LB,M,LE)
      ELSE
         NCBS = NCBE
         ICBS = ICBE
      END IF
C
      CALL OUVDIR(-NFBS,NPAGB,LPAGE,I,IPROT,M)
      IF ( LPAGE .NE. LPAGEB ) THEN
         WRITE (IMPRIM,150) LPAGEB,LPAGE
         STOP
      END IF
C
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      IF ( NFBE .NE. NFBS ) THEN
C
C        COPIE DES NBLOCB DE NFBE DANS NFBS
C        ---------------------------------
         DO 74 I=1,NBLOCB
            CALL LECDIR(-NFBE,NEB+I,M(IAB))
            CALL ECRDIR(-NFBS,NEB+I,M(IAB))
   74    CONTINUE
C
C        INITIALISATION DE LA MEMOIRE PAGINEE MP
C        ---------------------------------------
      END IF
      NBMAPA = NBLOCB
      IF ( NCODST .NE. 0 ) GOTO 91
C
C        LA MATRICE A EST DIAGONALE
C        --------------------------
         CALL DRDIMS(M,NFMUA,NEMUA,NBLOCA,M(IAMUA3),M(IAA),
     +               NFBS,NEB,NBLOCB,M(IAB3),M(IAB),NDSM,NTDL,NTYB)
         RETURN
C
C        LA MATRICE A EST SYMETRIQUE NON DIAGONALE
C        -----------------------------------------
   91    NUMPAG = 2
         CALL INITMP(M,NUMPAG,NBMAPA,LPAGEB,NTYB,CHAR4(NB),
     +               IAB,IMPRE,N,IANPAG)
         IF(N.LT.2 .AND. (N.NE.1 .OR. NBLOCB.NE.1) ) THEN
            WRITE (IMPRIM,160)
            STOP
         END IF
C
C     LES TABLEAUX DE LA MEMOIRE PAGINEE SONT DECALES DE 1
C     LA 1-ERE PAGE EST RESERVEE A CELLE DES LIGNES TRAITEES
C     C-A-D EMPLOYANT LA PARTIE DIAGONALE DE A
C
         IAN  = IANPAG+NBMAPA
         IAN1 = IAN+NBMAPA
          DEBUT = DINFO('CPU')
          CALL DRCHMS(M,N,M(IAN),M(IAN1),LPAGEB,NIVEAU,
     +               NFMUA,NEMUA,NBLOCA,M(IAMUA3),M(IAMU),M(IAA),
     +               NFBS,NEB,NBLOCB,M(IAB3),NDSM,NTDL,NTYB)
      FIN = DINFO('CPU')
      TEMPS=FIN-DEBUT
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1234) TEMPS
C
C     DESTRUCTION DE LA MEMOIRE PAGINEE
C     ---------------------------------
         IF (N .EQ. 1 ) GO TO 793
         N = N - 1
         DO 79 I=1,N
            CALL TUER(CHAR4(M(IANPAG+I)),M)
   79    CONTINUE
  793    I=INCANO(':MPZ',NUMPAG,3)
         CALL TUER(CHAR4(I),M)
C
C 100 FORMAT(1X,78('&')/' MODULE DRCHPS : ',20A4)                       #GB
C 110 FORMAT(' PROCESSING OPTION                     (NIVEAU) : ',I6,/, #GB
C    +       ' PRESENCE OF BOUNDARY CONDITIONS IN L.R. (NCLRL) : ',I6,/,#GB
C    +       ' INPUT D.S. NDL1            (NFNDL1 AND NINDL1) : ',2I6,/,#GB
C    +       ' INPUT D.S. MUA             (NFMUAE AND NIMUAE) : ',2I6,/,#GB
C    +       ' INPUT D.S. B                   (NFBE AND NIBE) : ',2I6,/,#GB
C    +       ' INPUT D.S. BDCL            (NFBDCL AND NIBDCL) : ',2I6,/,#GB
C    +       ' OUTPUT D.S. B                  (NFBS AND NIBS) : ',2I6/) #GB
C 120 FORMAT(/' %% ERROR DRCHPS : NFBE ',I6,' NFBS ',I6,                #GB
C    +        ' NFMUAE ',I6,/,20X,' THESE 3 VALUES MUST BE < 0',/)      #GB
C 130 FORMAT(/' %% ERROR DRCHPS : NCLRL MUST BE NULL '/)                #GB
C 140 FORMAT(/' %% ERROR DRCHPC : THE INPUT D.S. MUA IS NOT',           #GB
C    + ' FACTORISED',/)                                                 #GB
C 150 FORMAT(/' %% ERROR DRCHPS : LPAGE OF NFBE : ',I16/                #GB
C    +        ' LPAGE OF NFBS : ',I6/                                   #GB
C    +        ' THE PAGES OF THESE 2 FILES MUST BE THE SAME SIZE'/)     #GB
C 160 FORMAT(/' %% ERROR CHOLPS : THE SIZE OF THE SUPER ARRAY M',       #GB
C    +' IS INSUFFICIENT'/)                                              #GB
C 170 FORMAT(/' %% ERROR DRCHPC : MATRIX NON-SYMMETRIC (NCODST)',I6/)   #GB
C 180 FORMAT(' END OF MODULE DRCHPC  ',/,1X,78('&'))                    #GB
C1234 FORMAT(' ** SOLUTION EXECUTION TIME ',T45,D15.6,' S **')          #GB
C
  100 FORMAT(1X,78('&')/' MODULE DRCHPS : ',20A4/1X,78('&'),/)          #F
  110 FORMAT(' OPTION DE TRAITEMENT                  (NIVEAU) : ',I6,/, #F
     +       ' PRESENCE DE CONDITIONS LIMITES EN R.L. (NCLRL) : ',I6,/, #F
     +       ' S.D.E NDL1                  (NFNDL1 ET NINDL1) : ',2I6,/,#F
     +       ' S.D.E. MUA                  (NFMUAE ET NIMUAE) : ',2I6,/,#F
     +       ' S.D.E. B                        (NFBE ET NIBE) : ',2I6,/,#F
     +       ' S.D.E. BDCL                 (NFBDCL ET NIBDCL) : ',2I6,/,#F
     +       ' S.D.S. B                        (NFBS ET NIBS) : ',2I6/) #F
  120 FORMAT(/' %% ERREUR DRCHPS : NFBE ',I6,' NFBS ',I6,               #F
     +        ' NFMUAE ',I6,/,20X,' CES 3 VALEURS DOIVENT ETRE < 0',/)  #F
  130 FORMAT(/' %% ERREUR DRCHPS : NCLRL DOIT ETRE NUL '/)              #F
  140 FORMAT(/' %% ERREUR DRCHPS : LA S.D.E MUA N''EST PAS FACTORISEE',/#F
     +)                                                                 #F
  150 FORMAT(/' %% ERREUR DRCHPS : LPAGE DE NFBE : ',I6/                #F
     + ' LPAGE DE NFBS : ',I6/                                          #F
     +' LES PAGES DE CES  2 FICHIERS DOIVENT AVOIR MEME TAILLE '/)      #F
  160 FORMAT(/' %% ERREUR DRCHPS : SUPER-TABLEAU M TROP PETIT '/)       #F
  170 FORMAT(/' %% ERREUR DRCHPS : MATRICE NON SYMETRIQUE (NCODST)',I6/)#F
  180 FORMAT(1X,78('&')/' FIN DU MODULE DRCHPS  ',/,1X,78('&'))         #F
 1234 FORMAT(' ** TEMPS CALCUL RESOLUTION ',T45,D15.6,' S **')          #F
C
      END
