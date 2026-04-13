      SUBROUTINE SDRECH(M,NOMSD,NFSD,NCOMMO,LCOMMO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CE SP RETROUVE LES TABLEAUX DE LA SD  CENSEE ETRE EN
C  -----     MEMOIRE CENTRALE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -----------------------
C        M       : SUPER TABLEAU DE TRAVAIL
C        NOMSD   : NOM DE LA S.D
C        NFSD    : NUMERO DE SUPPORT DE LA S.D IL DOIT ETRE NUL
C        NCOMMO  : TABLEAU DU COMMON ASSOCIE A LA S.D DE LONGEUR LCOMMO
C  *********************************************************************
C   PROGRAMMEUR : B.MULLER   OCTOBRE 1985    INRIA  POSTE  5559
C  .....................................................................
      CHARACTER*4 CHAR4,NOMSD
      DIMENSION M(*),NCOMMO(LCOMMO)
  100 FORMAT('  %% ERREUR SDRECH: LE SP EST ACTIVE AVEC UN NUMERO',
     +   ' DE FICHIER NON NUL POUR LA S.D  ',A4)
  110 FORMAT('  %% ERREUR SDRECH: UN DES TABLEAUX DE LA SD ',A4,
     +   ' N''EST PAS EN MEMOIRE CENTRALE')
      IMPRIM   = IINFO('I')
      IF (NFSD .NE. 0)  THEN
         WRITE (IMPRIM,100) NOMSD
         CALL ARRET(88)
      ENDIF
      J1        = INCANO(NOMSD,0,4)
      NASD      = NCOMMO(2)
      IASD      = NCOMMO(3)
      CALL NOM(NASD,CHAR4(J1))
      IF(IASD .EQ. 0) CALL TROUVE(NYP,CHAR4(NASD),IASD,NCOMMO(4),
     +          N,M)
      IF (IASD .EQ. 0)  GOTO 5
      NCOMMO(2) = NASD
      NCOMMO(3) = IASD
      NTASD     = M(IASD + 31)
      IF (NTASD .GT. 0)  THEN
C
C LES TABLEAUX ASSOCIES
C
         J1        = INCANO(NOMSD,1,4)
         NASD      = NCOMMO(5)
         IASD      = NCOMMO(6)
         CALL NOM(NASD,CHAR4(J1))
         IF (IASD .EQ. 0) CALL TROUVE(NYP,CHAR4(NASD),IASD,NCOMMO(7),
     +             N,M)
         IF(IASD .EQ. 0) GOTO 5
         NCOMMO(5) = NASD
         NCOMMO(6) = IASD
         CALL RETASD(M,NFSD,M(IASD),NTASD)
      ENDIF
C
C     RECHERCHE DU TABLEAU NOMSD2
C     ----------------------------
      J1        = INCANO(NOMSD,2,4)
      NASD      = NCOMMO(8)
      IASD      = NCOMMO(9)
      CALL NOM(NASD,CHAR4(J1))
      IF(IASD .EQ. 0) CALL TROUVE(NYP,CHAR4(NASD),IASD,NCOMMO(10),
     +          N,M)
      IF (IASD .EQ. 0)  GOTO 5
      NCOMMO(8) = NASD
      NCOMMO(9) = IASD
C
C     TRAITEMENT DES S.D NE PRESENTANT PAS DE PROBLEMES PARTICULIERS
C     ---------------------------------------------------------------
      IF ( (NOMSD .EQ. 'HYMA') .OR. (NOMSD .EQ. 'ATRI') .OR.
     +     (NOMSD .EQ. 'B   ') .OR. (NOMSD .EQ. 'COOR') .OR.
     +     (NOMSD .EQ. 'TYNO') .OR. (NOMSD .EQ. 'TAE ') .OR.
     +     (NOMSD .EQ. 'GEOM') )  THEN
         NBTAB    = LCOMMO / 3
         DO 120 I = 4 , NBTAB
            J        = 3 * I
            NASD     = NCOMMO(J - 1)
            IASD     = NCOMMO(J)
            J1       = INCANO(NOMSD,I - 1,4)
            CALL NOM(NASD,CHAR4(J1))
            IF (IASD .EQ. 0) CALL TROUVE(NYP,CHAR4(NASD),IASD,
     +              NCOMMO(J + 1),N,M)
            IF (IASD .EQ. 0)  GOTO 5
            NCOMMO(J - 1) = NASD
            NCOMMO(J) = IASD
  120    CONTINUE
         RETURN
      ENDIF
C
C     TRAITEMENT DE LA S.D BDCL
C     --------------------------
      IF (NOMSD .EQ. 'BDCL')  THEN
         IASD      = NCOMMO(9)
         NCART     = M(IASD + 1)
         NCLRL     = M(IASD + 2)
         IF (NCART .GT. 0)  THEN
            DO 130 I = 4 , 5
               J        = 3 * I
               NASD     = NCOMMO(J - 1)
               IASD     = NCOMMO(J)
               J1       = INCANO(NOMSD,I - 1,4)
               CALL NOM(NASD,CHAR4(J1))
               IF (IASD .EQ. 0) CALL TROUVE(NYP,CHAR4(NASD),IASD,
     +                 NCOMMO(J + 1),N,M)
               IF (IASD .EQ. 0)  GOTO 5
               NCOMMO(J - 1) = NASD
               NCOMMO(J)     = IASD
  130       CONTINUE
         ENDIF
         IF (NCLRL .GT. 0)  THEN
            DO 140 I = 6 , 7
               J        = 3 * I
               NASD     = NCOMMO(J - 1)
               IASD     = NCOMMO(J)
               J1       = INCANO(NOMSD,I - 1,4)
               CALL NOM(NASD,CHAR4(J1))
               IF (IASD .EQ. 0) CALL TROUVE(NYP,CHAR4(NASD),IASD,
     +                  NCOMMO(J + 1),N,M)
               IF (IASD .EQ. 0)  GOTO 5
               NCOMMO(J - 1) = NASD
               NCOMMO(J)     = IASD
  140       CONTINUE
         ENDIF
         RETURN
      ENDIF
C
C     TRAITEMENT DES S.D FORC ET MILI
C     --------------------------------
      IF ( (NOMSD .EQ. 'FORC') .OR. (NOMSD .EQ. 'MILI') )THEN
         IASD1     = NCOMMO(9)
         DO 150 I = 1 , 8
            INDICE    = M(IASD1 + I - 1)
            IF (INDICE .GT. 0) THEN
               J         = 3 * (I + 3)
               J1        = INCANO(NOMSD,I + 2,4)
               NASD      = NCOMMO(J - 1)
               IASD      = NCOMMO(J)
               CALL NOM(NASD,CHAR4(J1))
               IF (IASD .EQ. 0) CALL TROUVE(NYP,CHAR4(NASD),
     +                 IASD,NCOMMO(J + 1),N,M)
               IF (IASD .EQ.  0) GOTO 5
               NCOMMO(J - 1)  = NASD
               NCOMMO(J)      = IASD
            ENDIF
  150    CONTINUE
         RETURN
      ENDIF
C
C     TRAITEMENT DES S.D MAIL,MPLR,MUA ,NOPO ,AMAT ET VVPR
C     -----------------------------------------------------
      IF ( (NOMSD .EQ. 'MAIL') .OR. (NOMSD .EQ. 'MPLR') .OR.
     +   (NOMSD .EQ. 'VVPR') .OR. (NOMSD .EQ. 'MUA ') .OR.
     +    (NOMSD .EQ. 'NOPO') .OR. (NOMSD .EQ. 'AMAT') ) THEN
         NBTAB    = LCOMMO / 3
         IASD     = NCOMMO(9)
         INDICE   = M(IASD + 6)
         IF (NOMSD .EQ. 'MAIL')  THEN
            J11      = 10
            J12      = 11
         ELSE IF (NOMSD .EQ. 'MPLR')  THEN
            J11      = 0
            J12      = 6
         ELSE IF (NOMSD .EQ. 'MUA ')  THEN
            J11      = 0
            J12      = 6
            INDICE   = M(IASD + 11)
         ELSE IF (NOMSD .EQ. 'NOPO')  THEN
            J11      = 0
            J12      = 4
            INDICE   = M(IASD + 24)
         ELSE IF (NOMSD .EQ. 'AMAT')  THEN
            NCOSD    = M(IASD + 5)
            NMASMS   = M(IASD + 8)
            INDICE   = 1
            J11      = 0
            J12      = 0
            IF (NCOSD .EQ. 0)  THEN
                J11     = 6
                INDICE  = -1
            ENDIF
            IF (NMASMS .EQ. 0)  THEN
                J12     = 7
                INDICE  = -1
            ENDIF
          ELSE
            J11      = 0
            J12      = 5
         ENDIF
         DO 160 I = 4 , NBTAB
            IF ( ( (I .EQ. J11) .OR. (I .EQ. J12 ) ) .AND.
     +           (INDICE .LE. 0) )  GOTO 160
            J        = 3 * I
            NASD     = NCOMMO(J - 1)
            IASD     = NCOMMO(J)
            J1       = INCANO(NOMSD,I - 1,4)
            CALL NOM(NASD,CHAR4(J1))
            IF (IASD .EQ. 0) CALL TROUVE(NYP,CHAR4(NASD),IASD,
     +              NCOMMO(J + 1),N,M)
            IF (IASD .EQ. 0)  GOTO 5
            NCOMMO(J - 1) = NASD
            NCOMMO(J) = IASD
  160    CONTINUE
         RETURN
      ENDIF
C
C     TRAITEMENT DES CAS D'ERREUR
C     ----------------------------
    5 WRITE (IMPRIM,110) NOMSD
      CALL IMATAB(M)
      CALL ARRET(88)
      END
