      SUBROUTINE SDDESC(M,ITYP,NFSD,NOMSD,NCOMMO,LCOMMO,NBTAB,NOPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTEUR DE LA S.D DE NOM NOMSD
C ---
C       POUR RAJOUTER UNE S.D INCREMENTEZ NBSD DE 1 ET ENTREZ SON NOM
C           DANS LE DATA DE LA MANIERE SUIVANTE
C          SI LA S.D EST EN ACCES DIRECT INCREMENTEZ SDDI DE 1
C              ET PLACEZ LE NOM DE LA S.D AU DEBUT DU DATA
C          SI LA S.D EST UNIQUEMENT EN ACCES SEQUENTIEL PLACEZ
C              SON NOM A LA FIN DU DATA
C       ET RAJOUTEZ UN PARAGRAPHE DESCRIPTEUR DE LA S.D
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C        M       : SUPER TABLEAU DE TRAVAIL
C        NCOMMO  : TABLEAU ASSOCIE A LA S.D
C        LCOMMO  : LONGEUR DU TABLEAU NCOMMO
C        NOMSD   : NOM DE LA S.D
C        NFSD    : NUMERO DE SUPPORT DE LA S.D
C        NOPT    : OPTION D'ECRITURE ET DE LECTURE
C                : >=0 ECRITURE
C                : <0 LECTURE SIMPLE VERIFICATION DU BON SIGNE DE NFSD
C  PARAMETRE DE SORTIE :
C  ---------------------
C         ITYP    : TABLEAU QUI CONTIENT LES TYPES DE CHAQUE
C                     TABLEAU DE LA S.D SI NOPT>=0 SINON INUTILE
C         NBTAB   : NOMBRE DE TABLEAU A ECRIRE OU A LIRE
C ......................................................................
C   PROGRAMMEUR : B.MULLER   OCTOBRE 1985     INRIA  POSTE 5559
C ......................................................................
      PARAMETER (NBSD = 18,SDDI = 5)
      CHARACTER*4 NOMSD,STOC(NBSD)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      DIMENSION M(*),ITYP(*),NCOMMO(LCOMMO)
      DATA STOC/'ATRI','B   ','HYMA','MUA ','VVPR','AMAT','BDCL',
     +          'COOR','FORC','MAIL','MILI','MPLR','NOPO','TAE ',
     +          'TYNO','GEOM','TABM','CTFR'/
   10 FORMAT(' %% ERREUR SDDESC : LA S.D. ',A,' A UN SUPPORT NFSD ',
     +         'EGALE A ',I3)
   20 FORMAT(' %% ERREUR SDDESC : LA S.D ',A,' N''EST PAS TRAITEE EN',
     +         ' ACCES DIRECT')
   30 FORMAT(' %% ERREUR SDDESC : LA S.D ',A,' N''EST PAS TRAITEE EN',
     +         ' ACCES SEQUENTIEL')
   40 FORMAT(' %% ERREUR SDDESC : LE NOM ENTRE ',A,' N''EST PAS CELUI',
     +         ' D''UNE S.D')
C
      IMPRIM  = IINFO('I')
      IF ( NFSD .EQ. 0 ) THEN
         WRITE(IMPRIM,10) NOMSD,NFSD
         STOP
      ENDIF
C
C     VERIFICATION QUE LE NOM DE LA S.D EXISTE
C     ----------------------------------------
      DO 90 I = 1 , NBSD
   90    IF (NOMSD .EQ. STOC(I)) GOTO 91
      WRITE(IMPRIM,40) NOMSD
      STOP
   91 CONTINUE
C
C     NFSD < 0  FICHIER EN ACCES DIRECT
C     ----------------------------------
      IF ( NFSD .LE. 0 ) THEN
         DO 92 I = 1 , SDDI
   92       IF (NOMSD .EQ. STOC(I)) GOTO 93
         WRITE(IMPRIM,20) NOMSD
         STOP
      ENDIF
   93 CONTINUE
C
C     NFSD > 0  FICHIER EN ACCES SEQUENTIEL
C     --------------------------------------
      IF ( ( NFSD .GE. 0 ) .AND. (NOMSD .EQ. 'HYMA') )  THEN
         WRITE(IMPRIM,30) NOMSD
         STOP
      ENDIF
      IF (NOPT .LT. 0)  RETURN
      IF (NOMSD .EQ. 'AMAT') THEN
            NBTAB   = 6
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LA S.D AMAT
C         ---------------------------------------------
         DO 100 I = 1,6
  100       ITYP(I)   = 1
         NTY       = M(NCOMMO(9) + 1)
         ITYP(7)   = NTY
         RETURN
      ENDIF
      IF ( (NOMSD .EQ. 'ATRI') .OR. (NOMSD .EQ. 'B   ') .OR.
     +     (NOMSD .EQ. 'COOR') ) THEN
         NBTAB   = 4
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LES S.D ATRI ,B ET COOR
C         --------------------------------------------------------
         DO 110 I = 1 ,4
  110       ITYP(I)   = 1
         NTY       = M(NCOMMO(9))
         ITYP(5)   = NTY
         RETURN
      ENDIF
      IF ( NOMSD .EQ. 'HYMA' )  THEN
         NBTAB   = 4
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LA S.D HYMA
C         ---------------------------------------------
         DO 120 I = 1,4
  120       ITYP(I)   = 1
         RETURN
      ENDIF
      IF (  (NOMSD .EQ. 'MPLR') .OR. (NOMSD .EQ. 'MUA ') )  THEN
         NBTAB    = 5
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LES S.D MPLR ET MUA
C         -----------------------------------------------------
         DO 130 I = 1 , 5
  130       ITYP(I)    = 1
         NTY      = M(NCOMMO(9))
         ITYP(6)  = NTY
         RETURN
      ENDIF
      IF ( NOMSD .EQ. 'TAE ' )  THEN
         NBTAB    = 5
         IATA2    = NCOMMO(9)
         NTACE    = M(IATA2 + 2)
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LA S.D TAE
C         ---------------------------------------------
         DO 140 I = 1 , 6
  140       ITYP(I)   = 1
         NTY      = 0
         DO 141 I = 1,NTACE
            IATA4     = NCOMMO(15)
            NM1       = M(IATA4 + 1 +4 * (I -1))
            NTY       = MAX(NTY,NM1)
  141    CONTINUE
         ITYP(7)  = NTY
         RETURN
      ENDIF
      IF ( NOMSD .EQ. 'NOPO' )  THEN
         NBTAB   = 6
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LA S.D NOPO
C         ---------------------------------------------
         DO 150 I = 1 , 6
  150       ITYP(I)   = 1
         NTY     = M(NCOMMO(9) + 22)
         ITYP(5) = NTY
         RETURN
      ENDIF
      IF ( NOMSD .EQ. 'TYNO' )  THEN
         NBTAB   = 7
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LA S.D TYNO
C         ---------------------------------------------
         DO 160 I = 1 , 8
  160       ITYP(I)   = 1
         RETURN
      ENDIF
      IF ( NOMSD .EQ. 'VVPR')  THEN
         NBTAB    = 3
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LA S.D VVPR
C         ---------------------------------------------
         DO 170 I = 1 , 3
  170       ITYP(I)   = 1
         ITYP(4)  = M(NCOMMO(9))
         ITYP(5)  = M(NCOMMO(9) + 2)
         RETURN
      ENDIF
      IF ( NOMSD .EQ. 'BDCL')  THEN
         NOPFI    = M(NCOMMO(9) + 3)
         IF (NOPFI .NE. 1)  THEN
             NBTAB    = 7
         ELSE
             NBTAB    = 3
         ENDIF
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LA S.D BDCL
C         ---------------------------------------------
         DO 180 I = 1 , 6
  180       ITYP(I)   = 1
         ITYP(5)  = M(NCOMMO(9))
         ITYP(7)  = M(NCOMMO(9))
         RETURN
      ENDIF
      IF ( ( NOMSD .EQ. 'FORC') .OR. (NOMSD .EQ. 'MILI') )  THEN
         NBTAB    = 11
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LES S.D FORC ET MILI
C         ---------------------------------------------
         DO 190 I = 1 , 11
  190       ITYP(I)  = 1
         RETURN
      ENDIF
      IF (NOMSD .EQ. 'MAIL') THEN
         NOPFI    = M(NCOMMO(9) + 11)
         IF( NOPFI .EQ. 0)    THEN
            NBTAB   = 22
         ELSE
            NBTAB   = 21
         ENDIF
C
C         REMPLISSAGE DU TABLEAU ITYP POUR LA S.D MAIL
C         ---------------------------------------------
         DO 200 I = 1 , 20
  200       ITYP(I)  = 1
         IF ( LONREE .EQ. 2)  THEN
            ITYP(21)  = 5
         ELSE
            ITYP(21)  = 2
         ENDIF
         ITYP(22)   = 7
         ITYP(5)    = 4
      RETURN
      ENDIF
      IF (NOMSD .EQ. 'GEOM')  THEN
         NBTAB      = 8
         DO 210 I = 1 , 8
  210       ITYP(I)   = 1
         ITYP(7)    = 2
      RETURN
      ENDIF
      IF ( NOMSD .EQ. 'TABM')   THEN
         NBTAB    = 8
         DO 220 I = 1 , 6
  220       ITYP(I)  = 1
         ITYP(7) = 2
         ITYP(8) = 2
      RETURN
      ENDIF
      IF ( NOMSD .EQ. 'CTFR')  THEN
         NBTAB = 14
         DO 230 I=1,14
  230    ITYP(I) = 1
         ITYP( 5) = 5
         ITYP( 8) = 5
         ITYP(10) = 2
         ITYP(12) = 5
         ITYP(13) = 5
      END IF
      END
