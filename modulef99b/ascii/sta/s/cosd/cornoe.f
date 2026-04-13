      SUBROUTINE CORNOE(M,NFMAIL,NIMAIL,NFCOOE,NICOOE,NFCOOS,NICOOS,
     +                  NTCOOS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTRUIRE LA SD COOR QUI CONTIENT LES COORDONNEES DES NOEUDS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES:
C  --------------
C     EN  ENTREE :
C     ------------
C    M             : SUPER TABLEAU DE TRAVAIL
C    NFMAIL,NIMAIL : NUMERO DE SUPPORT ET DE NIVEAU DE LA S.D.E MAIL
C    NFCOOE,NICOOE : NUMERO DE SUPPORT ET DE NIVEAU DE LA S.D.E COOE
C    NFCOOS,NICOOS : NUMERO DE SUPPORT ET DE NIVEAU DE LA S.D.S COOS
C    NTCOOS        : NOMBRE DE TABLEAUX A ASSOCIER A LA S.D.S COOS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : M. VIDRASCU
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION  M(*),NZMAIL(67),NZCOOR(16)
C
C  ADRESSER LA S.D MAIL
C  --------------------
      IMP = IINFO('I')
      IMPRE = IINFO('BAVARD')
      IF ( IMPRE .NE. 0 ) WRITE (IMP,1001)
C
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,
     +            NCMAIL,IACMAI)
      IAMAI2 = NZMAIL(9)
      IAMAI3 = NZMAIL(12)
      IANCEL = NZMAIL(39)
      IANNOT = NZMAIL(42)
      IAPTNO = NZMAIL(51)
      IAPTAA = NZMAIL(57)
      IATYEL = NZMAIL(60)
      IACRNP = NZMAIL(63)
      IAELEM = NZMAIL(66)
C
      NDIM   = M(IAMAI2)
      NE     = M(IAMAI3)
      NOE    = M(IAMAI3+1)
      NCOPNP = M(IAMAI2+7)
C
C   ADRESSER LA SD COOR DES POINTS
C   ------------------------------
      CALL SDREST(M,'COOR',NFCOOE,NICOOE,NZCOOR,16,
     +            NCCOOE,ICCOOE)
      IACOO4 = NZCOOR(15)
      IACOOE = IACOO4
      IF(NFCOOE.GT.0)READ(NFCOOE) LE,(M(IACOO4+I-1),I=1,LE)
      IF ( NICOOE .EQ. NICOOS ) THEN
         WRITE (IMP,1002) NICOOE
         STOP
      END IF
C
C    CREER LES PREMIERS TABLEAUX DE LA SDS COOR
C    ------------------------------------------
      NBRE=4
      IF (NCOPNP.EQ.1) NBRE=5
      CALL COPISD(M,'COOR',NBRE,NICOOE,NCCOOE,ICCOOE,NICOOS,NCCOOS,
     +           ICCOOS)
      IF(M(M(ICCOOS+2)+31).NE.0) CALL TUER(CHAR4(M(ICCOOS+4)),M)
      M(M(ICCOOS+2)+31)=NTCOOS
      M(ICCOOS+5) = 0
      M(ICCOOS+6) = 0
C
      CALL INICSD(M,'COOR',NICOOS,NZCOOR,16,NCCOOS,ICCOOS)
C
      IF (NTCOOS .NE. 0) CALL COTASD(M,NTCOOS,NTCOOS,
     1                         NZCOOR(5),NZCOOR(6),NZCOOR(7))
      IF (NCOPNP.EQ.1) GOTO 101
C
C     CREER LE TABLEAU COO4
C     ---------------------
      NCOO4  = NZCOOR(14)
      LCOO4  = NOE*NDIM
      IACOO4 = 0 
      CALL READRE(2,CHAR4(NCOO4),IACOO4,LCOO4,M,N)
      NZCOOR(15)= IACOO4 
      NZCOOR(16)= LCOO4 
C
C     MISE A JOUR DE COO2 ET COO3
C     ---------------------------
      IACOO2 = NZCOOR(9)
      IACOO3 = NZCOOR(12)
      M(IACOO2+3) = NOE
      M(IACOO3+1) = NOE
      NCACAR      = M(IAMAI2+6)
      NOPFI       = M(IAMAI2+11)
C     INITIALISATIONS
C     ----------------
      DO 22 I=1,LCOO4
            M(IACOO4+I-1) = 0
   22 CONTINUE
C     NOMBRE DE POINTS D'UNE ARETE
C     ---------------------------
C
      NN1    = 0
      NTRIA  = 0
      NTQUA  = 0
      NTYELM = M(IAMAI2+2)
      IF(NDIM.EQ.2) GO TO 20
      IATABA = 0
      CALL ADRESS(1,':TAB',IATABA,21,M)
   20 CALL NBNINT(NTYELM,NDIM,M(IANCEL),M(IANNOT),M(IAPTNO),M(IATYEL),
     +            M(IACRNP),NN1,NTRIA,NTQUA,M(IATABA),NSAMSO)
C
      IDEP=8
      IF(NCACAR.EQ.0) IDEP=7
      
      IA=IAELEM-1
C     -----------------------
C     BOUCLE SUR LES ELEMENTS
C     -----------------------
      DO 100  I=1,NE
C AS1          TOUS LES TABLEAUX SONT EN MEMOIRE CENTRALE (NOPFI=0)
              IF(NOPFI.EQ.0) GO TO 300
C AS2          CHAQUE TABLEAU CONSTITUE UN ENREGISTREMENT
              IA     = IAELEM-1
              READ(NFMAIL) LE,(M(IAELEM+I1-1),I1=1,LE)
  300         CONTINUE
              NFRON  = M(IA+3)
              NTYE   = M(IA+2)
              NTALIR = M(IA+5)
C             NOMBRE DE NOEUDS DE L'ELEMENT
              NNO    = M(IA+IDEP-1)
              NPO    = M(IA+IDEP+NNO)
              NCEL   = M(IANCEL+NTYE-1)
              CALL CORNO1(NDIM,NN1,NTRIA,NTQUA,M(IATABA),NCEL,NNO,
     +        M(IA+IDEP),NPO,M(IA+IDEP+NNO+1),M(IACOOE),M(IACOO4),
     +        NSAMSO)
              IA     = IA+IDEP-1+NNO
              CALL AELESU(M,NCOPNP,NTYE,NTALIR,IAPTAA,IATYEL,
     +                    IA,NFRON)
  100 CONTINUE
  101 CONTINUE
C
C     SAUVEGARDE DE LA SDS COOR
C     -------------------------
      CALL SDSAUV(M,'COOR',NFCOOS,NICOOS,NZCOOR,16,NCCOOS,ICCOOS,
     +                           NMCOOR)
      IF(NFCOOS.GT.0)WRITE(NFCOOS) LCOO4,(M(IACOO4+I-1),I=1,LCOO4)
      IF ( IMPRE .NE. 0 ) WRITE (IMP,1003)
C
C1001 FORMAT(/1X,78('&')/' MODULE CORNOE : ')                           #GB
C1002 FORMAT(' %% ERROR CORNOE : THE INPUT AND OUTPUT D.S. COOR HAVE',  #GB
C    +       'THE SAME LEVEL:',I6/)                                     #GB
C1003 FORMAT(' END OF MODULE CORNOE '/1X,78('&'))                       #GB
C
 1001 FORMAT(/1X,78('&')/' MODULE CORNOE : ')                           #F
 1002 FORMAT(' %% ERREUR CORNOE : LES SDE ET SDS COOR ONT LE ',         #F
     +       'MEME NIVEAU:',I6/)                                        #F
 1003 FORMAT(' FIN DU MODULE CORNOE '/1X,78('&'))                       #F
C
      END


