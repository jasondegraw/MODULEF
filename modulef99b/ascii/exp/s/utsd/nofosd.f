      SUBROUTINE NOFOSD(M,XM,DM,NFIC1,NFIC2,NIVSD,NOPT)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT    : PROGRAMME PERMETTANT DE TRANSFORMER UNE SD NON FORMATTEE
C -------- EN UNE SD FORMATTEE OU VICE VERSA
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C      M          : SUPER TABLEAU DE TRAVAIL EN EQUIVALENCE AVEC XM ET D
C      NFIC1      :  NUMERO DE SUPPORT DU FICHIER D'ENTREE
C      NFIC2      :  NUMERO DE SUPPORT DU FICHIER DE SORTIE
C      NOPT       : SI NOPT >= 0 ON TRANSFORME UNE S.D NON FORMATEE EN
C                   UNE S.D FORMATTEE
C                   SI NOPT < 0 ON EFFECTUE L'OPERATION INVERSE
C      NIVSD      : NIVEAU DE LA S.D
C *********************************************************************
C  PROGRAMMEUR : B.MULLER   JANVIER 1986   INRIA
C .....................................................................
      PARAMETER (NBMAX = 1000)
      CHARACTER*4 NOMSD, CHAR4
      DOUBLE PRECISION DM(*)
      DIMENSION M(*),XM(*),NCOMMO(100),NTAB(100)
   10 FORMAT( 6 I12)
   20 FORMAT( I8 , 18A4 ,/11A4 , 3I8 )
   30 FORMAT( I8 , (4E15.7) )
   40 FORMAT( I8 , (3D23.16) )
   60 FORMAT(1X,'** ERREUR NOFOSD  :  LE TYPE ',I8,' EST INCONNU')
  100 FORMAT(1X,'** ERREUR NOFOSD  :  LA S.D DE NOM ',A4,
     +     ' EST INCONNUE')
      IMPRIM   = IINFO('I')
C
C     LECTURE DU NOM DE LA SD
C
      REWIND(NFIC1)
      IF (NOPT .GE. 0) THEN
         READ(NFIC1) LE , (NTAB(I) , I = 1 , LE)
         READ(NFIC1) LE , (NCOMMO(I) , I = 1 , LE)
      ELSE
         READ(NFIC1,10) LE , (NTAB(I) , I = 1 , LE)
         READ(NFIC1,20) LE , (NCOMMO(I) , I = 1 , LE)
      ENDIF
      NOMSD    = CHAR4(NCOMMO(29))
C
C     DETERMINATION DE LA LONGEUR DU COMMON ASSOCIE A LA S.D
      LCOMMO   = 0
      IF ( (NOMSD .EQ. 'AMAT') .OR. (NOMSD .EQ. 'BDCL') .OR.
     +     (NOMSD .EQ. 'TAE ') )  LCOMMO  = 22
      IF ( (NOMSD .EQ. 'ATRI') .OR. (NOMSD .EQ. 'B   ') .OR.
     +     (NOMSD .EQ. 'COOR') .OR. (NOMSD .EQ. 'VVPR') )
     +                           LCOMMO  = 16
      IF ( (NOMSD .EQ. 'MUA ') .OR. (NOMSD .EQ. 'MPLR') .OR.
     +     (NOMSD .EQ. 'NOPO') ) LCOMMO  = 19
      IF ( (NOMSD .EQ. 'FORC') .OR. (NOMSD .EQ. 'MILI') )
     +                           LCOMMO  = 34
      IF ((NOMSD .EQ. 'TYNO') .OR. (NOMSD .EQ. 'GEOM')) LCOMMO  = 25
      IF (NOMSD .EQ. 'TABM')     LCOMMO  = 25
      IF (NOMSD .EQ. 'MAIL')     LCOMMO  = 67
      IF (LCOMMO .EQ. 0)  THEN
         WRITE (IMPRIM,100) NOMSD
         STOP
      ENDIF
      IF (NOPT .GE. 0) THEN
C
C     RESTITUTION DE LA S.D NON FORMATTEE ET SAUVEGARDE DE LA
C               S.D FORMATTEE
C
         CALL SDREST(M,NOMSD,NFIC1,NIVSD,NCOMMO,LCOMMO,NCSD,IACSD)
         CALL SDSAFO(M,NOMSD,NFIC2,NIVSD,NCOMMO,LCOMMO,NCSD,
     +              IACSD,NMOSD)
      ELSE
C
C     RESTITUTION DE LA S.D FORMATTEE ET SAUVEGARDE DE LA
C              S.D NON FORMATTEE
C
         CALL SDREFO(M,NOMSD,NFIC1,NIVSD,NCOMMO,LCOMMO,NCSD,IACSD)
         CALL SDSAUV(M,NOMSD,NFIC2,NIVSD,NCOMMO,LCOMMO,NCSD,
     +              IACSD,NMOSD)
      ENDIF
C
C     SAUVEGARDE DES TABLEAUX ECRIT A L'EXTERIEUR
C
      IF ( (NOMSD .EQ. 'FORC') .OR. (NOMSD .EQ. 'GEOM') .OR.
     +     (NOMSD .EQ. 'MILI') .OR. (NOMSD .EQ. 'NOPO') .OR.
     +     (NOMSD .EQ. 'TABM'))   GOTO 200
      IF (NOMSD .EQ. 'VVPR') THEN
         IADRE3 = NCOMMO(12)
         IADRE4 = NCOMMO(15)
         NTY3   = M(NCOMMO(9) )
         NTY4   = M(NCOMMO(9) + 2)
         IF ( NOPT .GE. 0 ) THEN
            READ(NFIC1,END = 200) LE , (M(IADRE3 + I - 1 ) , I = 1, LE)
            READ(NFIC1,END = 200) LE1 , (M(IADRE4 + I - 1) , I = 1,LE1)
            IF (NTY3 .EQ. 2) WRITE(NFIC2,30) LE , (XM(IADRE3 + I - 1) ,
     +        I = 1, LE)
            IF (NTY3 .EQ. 5)  THEN
              INDIDP = (IADRE3 + 1) / 2
              WRITE(NFIC2,40) LE , (DM(INDIDP + I - 1) ,I = 1, LE / 2)
            ENDIF
            IF (NTY4 .EQ. 2) WRITE(NFIC2,30) LE1 , (XM(IADRE4 + I - 1) ,
     +        I = 1, LE1)
            IF (NTY4 .EQ. 5)  THEN
              INDIDP = (IADRE4 + 1) / 2
              WRITE(NFIC2,40) LE1 , (DM(INDIDP + I - 1) ,I = 1,LE1 / 2)
            ENDIF
           ELSE
            IF (NTY3 .EQ. 2) READ(NFIC1,30,END = 200) LE ,
     +       (XM(IADRE3 + I - 1) , I = 1, LE)
            IF (NTY3 .EQ. 5) THEN
               INDIDP  = (IADRE3 +1) / 2
               READ(NFIC1,40,END = 200) LE ,
     +           (DM(INDIDP + I - 1) , I = 1, LE / 2)
            ENDIF
            IF (NTY4 .EQ. 2) READ(NFIC1,30,END =200) LE1 ,
     +        (XM(IADRE4 + I - 1) , I = 1, LE1)
            IF (NTY4 .EQ. 5) THEN
               INDIDP  = (IADRE4 + 1) / 2
               READ(NFIC1,40,END = 200) LE1 ,
     +           (DM(INDIDP + I - 1) , I = 1, LE1 / 2)
            ENDIF
            WRITE(NFIC2) LE , (M(IADRE3 + I - 1 ) , I = 1, LE)
            WRITE(NFIC2) LE1 , (M(IADRE4 + I - 1) , I = 1, LE1)
         ENDIF
         GOTO 200
      ENDIF
      IF (NOMSD .EQ. 'TAE ') THEN
         CALL SDTTAE(M,XM,DM,NCOMMO,NTAB,NFIC1,NFIC2,NOPT)
         GOTO 200
      ENDIF
      IF (NOMSD .EQ. 'BDCL') THEN
         NOPFI  =M(NCOMMO(9) + 3)
         IF (NOPFI .EQ. 1) THEN
C
C     CAS OU LES TABLEAUX BDC3,BDC4,BDC5,BDC6 SONT ECRITS A LA MAIN
C
            CALL SDTBDC(M,XM,DM,NCOMMO,NFIC1,NFIC2,NOPT)
            GOTO 200
         ELSE
C
C       LES TABLEAUX BDC3,BDC4,BDC5,BDC6 SONT ECRIT PAR SDSAUV
C        OU SDSAFO SUIVANT NOPT
           GOTO 200
        ENDIF
      ENDIF
C
C      TRAITEMENT DES S.D AMAT,ATRI,B,COOR,MAIL,MPLR,MUA,TYNO
C
C     ADRESSE DANS M DU TABLEAU RESTANT A LIRE POUR LES S.D B,COOR,ATRI
C
       NTY   = M(NCOMMO(9))
       IADRE = NCOMMO(15)
C
      IF (NOMSD .EQ. 'AMAT') THEN
         IADRE = NCOMMO(21)
         NTY   = M(NCOMMO(9) + 1)
      ENDIF
      IF( (NOMSD .EQ. 'MUA ') .OR. (NOMSD .EQ. 'MPLR') )
     +        IADRE = NCOMMO(18)
      IF (NOMSD .EQ. 'TYNO') THEN
              NTY   = 1
              IADRE = NCOMMO(24)
      ENDIF
      IF (NOMSD .EQ. 'MAIL' ) THEN
         IF (M(NCOMMO(9) + 11 ) .EQ. 0) GOTO 200
         IADRE = NCOMMO(66)
         NTY   = 1
      ENDIF
C
C     CAS GENERAL
      IF (NOPT .GE. 0) THEN
         DO  110 J = 1 , NBMAX
            READ(NFIC1,END = 200) LE , (M(IADRE + I - 1) ,I = 1 , LE)
            IF (NTY .EQ. 1) WRITE(NFIC2,10) LE,
     +             (M(IADRE + I - 1) , I = 1 , LE)
            IF (NTY .EQ. 2) WRITE(NFIC2,30) LE,
     +                (XM(IADRE + I - 1) , I = 1 , LE)
            IF (NTY .EQ. 5) THEN
               INDIDP = (IADRE + 1) / 2
               LE1    = LE/2
               WRITE(NFIC2,40) LE , (DM(INDIDP + I - 1 ) , I = 1 , LE1)
            ENDIF
  110   CONTINUE
      ELSE
         DO 120 J = 1 , NBMAX
            IF (NTY .EQ. 1) READ(NFIC1,10,END = 200) LE,
     +             (M(IADRE + I - 1) , I = 1 , LE)
            IF (NTY .EQ. 2) READ(NFIC1,30,END = 200) LE,
     +                (XM(IADRE + I - 1) , I = 1 , LE)
            IF (NTY .EQ. 5) THEN
               INDIDP = (IADRE + 1) / 2
               READ(NFIC1,40,END = 200) LE ,
     +               (DM(INDIDP + I - 1) , I = 1 , LE/2)
           ENDIF
           WRITE(NFIC2) LE , (M(IADRE + I - 1)  , I = 1 , LE)
  120   CONTINUE
      ENDIF
  200 CONTINUE
      NOCSD = INCANO(NOMSD,NIVSD,3)
C
C     DESTRUCTION DES TABLEAUX ADRESSES LORS DE LA RESTITUTION DE LA S.D
C
      DO 130 I = 1 , LCOMMO / 3
         NCSD    = INCANO(CHAR4(NOCSD),I,4)
         NOMSD   = CHAR4(NCSD)
         CALL TUER(NOMSD,M)
  130 CONTINUE
      END
