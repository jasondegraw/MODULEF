       SUBROUTINE MUABPC(M,NFMUA,NIMUA,NFBE,NIBE,NFBS,NIBS,IOPT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PRODUIT D UNE S.D.E. MUA PAR UNE S.D.E. B
C  ---   OU DE SA TRANSPOSEE
C        C A D D UNE MATRICE PROFIL PAR NDSM VECTEURS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  --------------------
C  M     : SUPER-TABLEAU DE TRAVAIL
C  NF(NI)SD : FICHIER ET NIVEAU DES SDE MUA ET B ( NF >= 0 )
C  NF(NI)BS : FICHIER ET NIVEAU DE LA S.D.S. B   ( NF >= 0 )
C  IOPT    = 0 : PRODUIT A PAR BE
C          = 1 : PRODUIT TRANSPOSEE DE A BE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS OCTOBRE  1979
C  PROGRAMMEUR : TECHSONIC   1994      TEL : 93 74 94 71         
C  ..................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),KMUA(19),KB(16)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU  ,IAMU  ,LMU  ,NA   ,IAA   ,LA
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB ,IAB ,LB
      EQUIVALENCE (KMUA(1),NEMUA),(KB(1),NEB)
C
C     IMPRESSION DU TITRE
C     -------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,101) NFMUA,NIMUA,NFBE,NIBE,NFBS,
     +                                       NIBS
      IF(NFMUA .GE.0 .AND. NFBE .GE. 0 .AND. NFBS .GE. 0) GOTO 6
      WRITE (IMPRIM,110) NFMUA,NFBE,NFBS
      STOP
C
C      RESTAURATION DE LA S.D.E. MUA
C      -----------------------------
    6 CALL SDREST(M,'MUA ',NFMUA,NIMUA,KMUA,19,NCMUA,ICMUA)
      IF(NFMUA.GT.0) READ(NFMUA) LE,(M(IAA-1+I),I=1,LE)
      NTY    = M(IAMUA2   )
      NCODSA = M(IAMUA2+ 5)
      ND     = M(IAMUA2+ 8)
      NOE    = M(IAMUA2+ 9)
      NTDL   = M(IAMUA2+10)
C
C     RESTAURATION DE LA S.D.E. B
C     ---------------------------
      CALL SDREST(M,'B   ',NFBE,NIBE,KB,16,NCBE,ICBE)
      IF(NFBE .GT. 0) READ(NFBE) LE,(M(IAB-1+I),I=1,LE)
      NTY1   = M(IAB2)
      NDSM   = M(IAB2+2)
      NOE1   = M(IAB2+6)
      ND1    = M(IAB2+8)
      NTDL1  = M(IAB2+9)
      NCODSB = M(IAB2+10)
      NERROR = 0
      IF(NCODSB .EQ. -1) GOTO 11
      WRITE (IMPRIM,130) NCODSB
      NERROR = 1
C
C     ETUDE DE COMPATIBILITE
C     ----------------------
   11 IF(NTY.EQ.NTY1
     +.AND. ND.EQ.ND1 .AND. NOE.EQ.NOE1 .AND. NTDL.EQ.NTDL1)  GOTO 2
      WRITE (IMPRIM,120) NTY,NTY1,ND,ND1,NOE,NOE1,NTDL,NTDL1
      NERROR=1
    2 IF(NERROR.NE.0) STOP
      CALL TYPMOT(NTY,NBREMO)
C
C     SI LA S.D.E. B EST AUSSI LA S.D.S. B CREATION D UN TABLEAU BS
C     -------------------------------------------------------------
      NBE    = NB
      IABE   = IAB
      LE     = NBREMO * NDSM * NTDL
      IF ( NIBE .EQ. NIBS ) THEN
C
         NB     = ICHAR4(':BS ')
         IAB    = 0
         LB     = 0
         NCBS   = NCBE
         ICBS   = ICBE
C
C     LA S.D.E. B ET LA S.D.S. B SONT DIFFERENTES
C     -------------------------------------------
      ELSE

         CALL COPISD(M,'B   ',4,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
         CALL INICSD(M,'B   ',NIBS,KB,16,NCBS,ICBS)
C
      ENDIF
C
      LB    = MAX0(LE,LB)
      CALL READRE(NTY,CHAR4(NB),IAB,LB,M,I)
C
      IF (IOPT .EQ. 0) THEN
C
C        CALCUL DU PRODUIT BS <= A * BE
C        ------------------------------
         IF (NTY .EQ. 2) THEN
            CALL APBEBR(NCODSA,M(IAMU),M(IAA),M(IABE),NDSM,NTDL, M(IAB))
         ELSE IF (NTY .EQ. 5) THEN
            CALL APBEBD(NCODSA,M(IAMU),M(IAA),M(IABE),NDSM,NTDL, M(IAB))
         ELSE IF (NTY .EQ. 6) THEN
            CALL APBEBC(NCODSA,M(IAMU),M(IAA),M(IABE),NDSM,NTDL, M(IAB))
         ELSE 
            WRITE (IMPRIM,140) NTY 
         ENDIF
C
      ELSE IF (IOPT .EQ. 1) THEN
C                               T
C        CALCUL DU PRODUIT BS <= A * BE
C        ------------------------------
         IF (NTY .EQ. 2) THEN
            CALL TAPBER(NCODSA,M(IAMU),M(IAA),M(IABE),NDSM,NTDL, M(IAB))
         ELSE IF (NTY .EQ. 5) THEN
            CALL TAPBED(NCODSA,M(IAMU),M(IAA),M(IABE),NDSM,NTDL, M(IAB))
         ELSE 
            WRITE (IMPRIM,140) NTY 
         ENDIF
C
      ELSE
C
            WRITE (IMPRIM,150) IOPT
C
      ENDIF
C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
   15 IF (NIBE .NE. NIBS) GOTO 16
C
C     MISE A JOUR DU DERNIER TABLEAU DE LA S.D.S. B
C
      CALL TUER(CHAR4(NBE),M)
      CALL RENOMM(CHAR4(NB),CHAR4(NBE),IAB,LB,M)
C
   16 CALL SDSAUV(M,'B   ',NFBS,NIBS,KB,16,NCBS,ICBS,NMBS)
      IF(NFBS .GT. 0) WRITE(NFBS) LE,(M(IAB-1+I),I=1,LE)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
C
  100 FORMAT(1X,78('&')/' MODULE MUABPC : ',20A4/1X,78('&'))
  200 FORMAT(1X,78('&')/' FIN DU MODULE MUABPC '/1X,78('&'))
  101 FORMAT(/' S.D.E. MUA ( NFMUA ET NIMUA ) : ',2I6/
     +        ' S.D.E. B   ( NFBE  ET NIBE  ) : ',2I6/
     +        ' S.D.S. B   ( NFBS  ET NIBS  ) : ',2I6)
  110 FORMAT(/' %% ERREUR MUABPC : NFMUA =',I5,' NFBE =',I5,' NFBS ='
     +,I5/    '    CES VALEURS DOIVENT ETRE NON NEGATIVES')
  120 FORMAT(/' %% ERREUR MUABPC : LES CARACTERISTIQUES SUIVANTES
     + DE LA MATRICE ET DES VECTEURS DOIVENT ETRE IDENTIQUES :'/
     +'    TYPE (NTY) : ',2I5/
     +'    NOMBRE DE D.L PAR NOEUDS (ND) : ',2I5/
     +'    NOMBRE DE NOEUDS (NOE) : ',2I7/
     +'    ORDRE DE LA MATRICE ET DES VECTEURS (NTDL) : ',2I8)
  130 FORMAT(/'  %% ERREUR MUABPC : CODE STOCKAGE DE B : ',I5)
  140 FORMAT(/'  %% ERREUR MUABPC : NTY DIFFERENT DE 2 OU 5 : ',I5)
  150 FORMAT(/'  %% ERREUR MUABPC : IOPT =',I5,'OPTION NON PROGRAMMEE')
C
      END
