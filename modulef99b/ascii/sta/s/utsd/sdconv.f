      SUBROUTINE SDCONV(M)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT    : PROGRAMME D'INTERFASE SERVANT POUR LA MODIFICATION
C -------- DE LA LECTURE D'UNE STRUCTURE DE DONNEE EN ACCES SEQUENTIEL
C  PROGRAMME PERMETTANT DE TRANSFORMER UN FICHIER CONTENANT
C  UNE S.D ECRITE AVEC LES ANCIENS PROGRAMMES EC....
C  EN UNE S.D LISIBLE PAR LE PROGRAMME LESD
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C      NOMFI1     : NOM DU FICHIER CONTENANT LA S.D NON CONFORME
C      NOMFI2     : NOM DU FICHIER CONTENANT LA NOUVELLE S.D
C *********************************************************************
C  PROGRAMMEUR : B.MULLER   OCTOBRE 1985   INRIA   POSTE  5559
C .....................................................................
       PARAMETER ( NARBIT = 10000)
      CHARACTER*72 NOMFI1,NOMFI2
      CHARACTER*4 NOMSD, CHAR4
      DIMENSION M(*),LONG(30),NCOMMO(100),ITYPE(30)
   60 FORMAT(1X,'**SDCONV NE CONVERTI PAS LA S.D BDCL AVEC L''OPTION',
     +   ' NOPFI =1')
   80 FORMAT(1X,'--NOM DE LA STRUCTURE DE DONNEE A CONVERTIR')
   90 FORMAT(1X,'--NOM DE LA STRUCTURE DE DONNEE  CONVERTIE')
  100 FORMAT(1X,'** ERREUR SDCONV  :  LA S.D DE NOM ',A4,
     +     ' EST INCONNUE')
      IMPRIM   = IINFO('I')
C
C      OUVERTURE DES FICHIERS
C      -----------------------
      WRITE(IMPRIM,80)
   70 CALL LIBCAR(NOMFI1)
      NFIC1    = 50
      CALL OUVRIR(NFIC1,NOMFI1,'OLD,UNFORMATTED',0,IOSTAT)
      IF (IOSTAT .NE.0) GOTO 70
      NFIC2    = 51
      WRITE(IMPRIM,90)
      CALL LIBCAR(NOMFI2)
      CALL OUVRIS(NFIC2,NOMFI2,'UNFORMATTED',0)
      REWIND NFIC1
      READ(NFIC1) LONG(1) , (M(I) , I = 1 , LONG(1))
      NOMSD    = CHAR4(M(29))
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
      IF (NOMSD .EQ. 'TYNO')     LCOMMO  = 25
      IF (NOMSD .EQ. 'MAIL')     LCOMMO  = 67
      IF (LCOMMO .EQ. 0)  THEN
         WRITE (IMPRIM,100) NOMSD
         STOP
      ENDIF
      NBTASD  = LCOMMO / 3
      NTASD   = M(32)
      IF (NTASD .GT. 0) THEN
         READ(NFIC1) LONG(2)
         DO 200 I = 1 , NTASD
            READ(NFIC1)
  200    CONTINUE
      ELSE
         LONG(2) = 0
      ENDIF
C
C      LECTURE DU TABLEAU 2
C      ---------------------
      READ(NFIC1) LONG(3) , ( M(I) ,I =1 ,LONG(3))
      NCOMMO(9)    = 1
      NCOMMO( 10)  = LONG(3)
      NOPT         = 1
      NOPFI        = 0
      IF (NOMSD .EQ. 'BDCL') THEN
        NOPFI = M(4)
        IF (NOPFI .NE. 0) THEN
          WRITE(IMPRIM,60)
          STOP
        ENDIF
      ENDIF
      IF (NOMSD .EQ. 'TAE ') THEN
         NTACE  = M(3)
         M(3) = 0
      ENDIF
      CALL SDDESC(M,ITYPE,NFIC1,NOMSD,NCOMMO,
     +            LCOMMO,NBTAB,NOPT)
      IREP        = 4
      IF (NOMSD .EQ. 'TAE ') THEN
C
C       RECHERCHE DU TYPE DU TABLEAU TAE7
C
         LONG(5)  = NTACE * 4
         LONG(4)  = M(7) + M(8)
         READ(NFIC1)LE , (M1 ,I = 1 , LONG(4))
     +           ,(M(I) ,I =1,LONG(5))
         NTY    = 0
         DO 210 I = 1, NTACE
            NM1     = M(2 + 4 * (I - 1))
            NTY     = MAX(NTY,NM1)
  210    CONTINUE
         ITYPE(7) = NTY
         IREP        = 6
      ENDIF
      IF (NOMSD .EQ. 'NOPO') THEN
         NOP3     = M(25)
         IF (NOP3 .LE. 0) THEN
            LONG(4)    = 0
            IREP       = 5
         ENDIF
      ENDIF
      IF (NOMSD .EQ. 'MAIL') THEN
         NCACAR    = M(7)
         LONG(10)  = M(6)
         LONG(4)   = M(9)
         LONG(5)   = M(2) * 4
         LONG(6)   = M(5)
         DO 30 J = 13, 19
   30       LONG(J)   = M(3)
         LONG(12)  = 4 * M(3)
         LONG1     = LONG(4) + LONG(5)
         READ(NFIC1) LE,(M(I) , I = 1 ,LONG(4))
     +                 ,(M(I + LONG(4)), I = 1, LONG(5))
     +                 ,(M(I + LONG1), I = 1, LONG(6))
         CALL SOMMEM(LONG1 + 1,LONG(6),M,L)
         LONG(7)   = L
         LONG(8)   = L
         READ(NFIC1) LE ,(M(I) ,I = 1 ,L)
     +                  ,(M(I + L) ,I =1 , L)
         CALL SOMMEM(L + 1,L,M,LL)
         LONG(9)    = LL
         READ(NFIC1)
         IF (NCACAR .GT. 0) THEN
            READ(NFIC1) LE, (M(I) , I =1 ,LONG(10))
            CALL SOMMEM(1,LONG(10),M,L)
            LONG(11)   = L
            READ(NFIC1)
         ELSE
            LONG(10)   = 0
            LONG(11)   = 0
         ENDIF
         READ(NFIC1)
         IREP    = 20
      ENDIF
      IF ( (NOMSD .EQ. 'FORC') .OR. (NOMSD .EQ. 'MILI') ) THEN
         DO 270 I = 1 , 8
            IF (M(I) .GT. 0) THEN
               READ(NFIC1) LE
               LONG(I + 3)  = LE
            ENDIF
  270    CONTINUE
         GOTO 10
      ENDIF
      IF (NOMSD .EQ. 'MPLR') THEN
          LONG(4)  = M(6)
          LONG(5)  = M(5) * 2
          IF (M(10) .LT. 0) LONG(5) = 3 * M(5)
          LONG(6)  = M(8)
          GOTO 10
      ENDIF
      IF (NOMSD .EQ. 'TYNO')  THEN
         LONG(4)   = 4 * M(3)
         LONG(5)   = M(4)
         LONG(6)   = M(2) + 1
         READ(NFIC1)
         IREP      = 7
      ENDIF
      IF (NOMSD .EQ. 'AMAT')  THEN
         READ(NFIC1) LONG(4)
         READ(NFIC1) LONG(5)
         IF (M(6) .EQ. 0) THEN
            LONG(6)    = 0
         ELSE
           READ(NFIC1) LONG(6)
         ENDIF
         IREP    = 7
      ENDIF
      DO 220 I = IREP , NBTASD
  220    READ(NFIC1,END=10) LONG(I)
C
C       REMPLISSAGE DU FICHIER NFIC2
C
   10 CONTINUE
      REWIND NFIC2
      REWIND NFIC1
      LE = 2 * NBTASD + 1
      WRITE(NFIC2)  LE , NBTAB,(LONG(I) ,I = 1 ,NBTASD),(ITYPE(I)
     +  ,I = 1,NBTASD)
         IF (NTASD .EQ. 0) THEN
            INDICE = 2
         ELSE
            INDICE = NTASD + 1
         ENDIF
         DO 260 J =1 ,INDICE
            READ(NFIC1) LE,(M(I) , I =1 ,LE)
            IF (LE .GT. 0) WRITE(NFIC2) LE , (M(I), I =1 ,LE)
  260    CONTINUE
      IF ( (NOMSD .EQ. 'BDCL' ) .AND. (NOPFI .EQ. 0) ) THEN
            DO 230 J = 1,2
               READ(NFIC1,END=20) LE,L1,(M(I) ,I = 1 , L1),L2 ,
     +         (M(I + L1 ) ,I = 1, L2)
               WRITE(NFIC2) L1,(M(I),I = 1, L1)
               WRITE(NFIC2) L2,(M(I + L1) ,I = 1, L2)
  230    CONTINUE
         RETURN
      ENDIF
      IF (NOMSD .EQ. 'MAIL')  THEN
         READ(NFIC1) LE ,(M(I), I = 1,LONG(4))
     +                  ,(M(I + LONG(4)) ,  I = 1 ,LONG(5))
     +                  ,(M(I + LONG1) , I =1 , LONG(6))
         IF (LONG(4) .GT . 0) WRITE(NFIC2) LONG(4), (M(I) ,I=1,LONG(4))
         IF (LONG(5) .GT . 0) WRITE(NFIC2) LONG(5),
     +        (M(I + LONG(4)) ,I=1,LONG(5))
         IF (LONG(6) .GT. 0) WRITE(NFIC2) LONG(6)
     +             ,(M(I + LONG1) ,I=1,LONG(6))
         READ(NFIC1) LE,(M(I), I =1 ,LONG(7))
     +                 ,(M(I + LONG(7)), I =1 ,LONG(8))
         IF (LONG(7) .GT. 0) WRITE(NFIC2) LONG(7),
     +            (M(I), I=1,LONG(7))
         IF (LONG(8) .GT. 0) WRITE(NFIC2) LONG(8),
     +            (M(I + LONG(7)), I=1,LONG(8))
            READ(NFIC1) LE, (M(I) ,I=1 ,LONG(9))
         IF (LONG(9) .GT. 0) WRITE(NFIC2) LONG(9),
     +            (M(I), I=1,LONG(9))
         IF (NCACAR .GT. 0)  THEN
            READ(NFIC1) LE, (M(I) ,I=1 ,LONG(10))
            IF (LONG(10) .GT. 0) WRITE(NFIC2) LONG(10),
     +               (M(I), I=1,LONG(10))
            READ(NFIC1) LE ,(M(I) ,I=1 ,LONG(11))
            IF (LONG(11) .GT. 0) WRITE(NFIC2) LONG(11),
     +               (M(I), I=1,LONG(11))
         ENDIF
         I1   = LONG(12)
         I2   = LONG(13)
         I3   = I1 + I2
         I4   = I3 + I2
         I5   = I4 + I2
         I6   = I5 + I2
         I7   = I6 + I2
         I8   = I7 + I2
         READ(NFIC1) LE ,(M(I) , I =1 ,LONG(12))
     +                  ,(M(I + I1) ,I =1,LONG(13))
     +                  ,(M(I + I3) ,I =1,LONG(14))
     +                  ,(M(I + I4) ,I =1,LONG(15))
     +                  ,(M(I + I5) ,I =1,LONG(16))
     +                  ,(M(I + I6) ,I =1,LONG(17))
     +                  ,(M(I + I7) ,I =1,LONG(18))
     +                  ,(M(I + I8) ,I =1,LONG(19))
         IF (LONG(12) .GT. 0) WRITE(NFIC2) LONG(12),
     +            (M(I), I=1,LONG(12))
         IF (LONG(13) .GT. 0) THEN
            WRITE(NFIC2) LONG(13),(M(I + I1) ,I=1,LONG(13))
            WRITE(NFIC2) LONG(14),(M(I + I3) ,I=1,LONG(14))
            WRITE(NFIC2) LONG(15),(M(I + I4) ,I=1,LONG(15))
            WRITE(NFIC2) LONG(16),(M(I + I5) ,I=1,LONG(16))
            WRITE(NFIC2) LONG(17),(M(I + I6) ,I=1,LONG(17))
            WRITE(NFIC2) LONG(18),(M(I + I7) ,I=1,LONG(18))
            WRITE(NFIC2) LONG(19),(M(I + I8), I=1,LONG(19))
         ENDIF
      ENDIF
      IF (NOMSD .EQ. 'TAE ') THEN
         READ(NFIC1) LE,(M(I) ,I =1,LONG(4))
     +                 ,(M(I + LONG(4)) ,I=1,LONG(5))
         IF (LONG(4) .GT. 0) WRITE(NFIC2) LONG(4),
     +            (M(I), I=1,LONG(4))
         IF (LONG(5) .GT. 0) WRITE(NFIC2) LONG(5),
     +            (M(I + LONG(4)), I=1,LONG(5))
      ENDIF
      IF (NOMSD .EQ. 'MPLR') THEN
         READ(NFIC1) LE ,(M(I) ,I = 1, LONG(4))
     +                  ,(M(I + LONG(4)) , I =1 , LONG(5))
         IF (LONG(4) .GT. 0) WRITE(NFIC2) LONG(4),
     +            (M(I), I = 1 , LONG(4))
         IF (LONG(5) .GT. 0) WRITE(NFIC2) LONG(5),
     +            (M(I + LONG(4)), I = 1 , LONG(5))
      ENDIF
      IF (NOMSD .EQ. 'TYNO')  THEN
         I1   = LONG(4) + LONG(5)
         READ(NFIC1) LE ,(M(I) ,I = 1 , LONG(4))
     +                  ,(M(I + LONG(4)) ,I =1 , LONG(5))
     +                  ,(M(I + I1) ,I =1 , LONG(6))
         IF (LONG(4) .GT. 0) WRITE(NFIC2) LONG(4),
     +            (M(I), I = 1 , LONG(4))
         IF (LONG(5) .GT. 0) WRITE(NFIC2) LONG(5),
     +            (M(I + LONG(4)), I = 1 , LONG(5))
          IF (LONG(6) .GT. 0) WRITE(NFIC2) LONG(6),
     +            (M(I + I1) ,I = 1 , LONG(6))
      ENDIF
      DO 240 J = 1 ,NARBIT
        READ(NFIC1,END=20) LE, (M(I) ,I =1 ,LE)
         IF (LE .GT. 0 ) WRITE(NFIC2) LE,(M(I) ,I =1 ,LE)
  240 CONTINUE
   20 CLOSE(NFIC1)
      CLOSE(NFIC2)
      END
