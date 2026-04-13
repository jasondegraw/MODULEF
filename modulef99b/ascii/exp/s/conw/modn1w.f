      SUBROUTINE MODN1W(M,XM,DM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C MODIFIER NOPO ( COORDONNEES OU VALEUR D'UN TABLEAU )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMSD1,OUINON*4
      LOGICAL ITEST,ISORT
      DIMENSION M(*),XM(*)
      DOUBLE PRECISION DM(*)
  100 FORMAT(1X,15('*')/' APPEL DE MODNO1 : ( MODIFIER NOPO ) '
     +      /1X,15('*')/)
  110 FORMAT(' -- NOM DU FICHIER DE LA S.D.E. NOPO ? ')
  120 FORMAT(' -- PARAMETRE D''IMPRESSION ? ')
  130 FORMAT(' -- TYPE DE LA MODIFICATION  : 0  COORDONNEES'/
     +       '                               1  VALEUR      ? ')
  150 FORMAT(' -- NOMBRE DE POINTS A MODIFIER ? ')
  160 FORMAT(' -- LES',I6,' NOUVELLES COORDONNEES DU POINT',I6,' ?')
  170 FORMAT(' -- NOM DU TABLEAU MODIFIE'/'    ** NIVEAU ',I6,'     ?')
  180 FORMAT(' -- NOMBRE DE VALEURS A MODIFIER ? ')
  190 FORMAT(' -- TYPE DE CES VALEURS OU DU TABLEAU ',A4,' ? ')
  200 FORMAT(' -- LA NOUVELLE VALEUR DE ',A4,' ( ',I6,' )  ? ')
  210 FORMAT(' -- NOM DU FICHIER ET NIVEAU DE LA S.D.S. NOPO ? '/
     +       ' ** NIVEAU DIFFERENT DE : ',I6)
  220 FORMAT(' -- LES NUMEROS DES ',I6,' POINTS ? ')
  230 FORMAT(' -- LES INDICES DES ',I6,' VALEURS ? ')
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
    4 WRITE (IMPRIM,110)
      CALL LIBCAR(NOMSD1)
      NFSD = 10
      CLOSE(NFSD)
      CALL TRUNIT (NFSD)
      CALL OUVRIR(NFSD,NOMSD1,'OLD,UNFORMATTED',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 4
      CALL SDLEC2(M,NFSD,':XTB',IATAB2,LONG2,OUINON,NBTA1,NINOPE)
      NDIM = M(IATAB2)
      CALL TUER(':XTB',M)
C
      WRITE (IMPRIM,210) NINOPE
      CALL LIBCAR(NOMSD1)
      CALL LIBENT(NINOPS)
      NFSDS = 11
      CLOSE(NFSDS)
      CALL TRUNIT (NFSDS)
      CALL OUVRIS(NFSDS,NOMSD1,'UNFORMATTED',0)
C
      WRITE (IMPRIM,130)
      CALL LIBENT(ICHOIX)
C
      IACOOR = 1
      IAVAL  = 1
      IF ( ICHOIX .EQ. 0 ) THEN
         WRITE (IMPRIM,150)
         CALL LIBENT(NBRE)
C                                                   NUME ------
         IANUME = 0
         LNUME  = NBRE + 1
         CALL READRE(1,'NUME',IANUME,LNUME,M,NRET)
C
         WRITE (IMPRIM,220) NBRE
         CALL LECTUT(1,M(IANUME),NBRE)
         M(IANUME + NBRE ) = 0
C                                                   COOR ------
         IACOOR = 0
         LCOOR  = NDIM * NBRE
         CALL READRE(2,'COOR',IACOOR,LCOOR,M,NRET)
C
         IAC = IACOOR
         DO 2 J=1,NBRE
            WRITE (IMPRIM,160) NDIM,M(IANUME+J-1)
            DO 1 K=1,NDIM
               CALL LIBRSP(XM(IAC))
               IAC = IAC + 1
    1       CONTINUE
    2    CONTINUE
                           ELSE
         WRITE (IMPRIM,170) NINOPS
         CALL LECTU1(4,NAME)
         WRITE (IMPRIM,180)
         CALL LIBENT(NBRE)
         WRITE (IMPRIM,190) NAME
         CALL LIBENT(NTYPE)
C                                                   NUME ------
         IANUME = 0
         LNUME = NBRE + 1
         CALL READRE(1,'NUME',IANUME,LNUME,M,NRET)
C
         WRITE (IMPRIM,230) NBRE
         CALL LECTUT(1,M(IANUME),NBRE)
         M(IANUME + NBRE ) = 0
C                                                   VALE ------
         IAVAL = 0
         CALL READRE(NTYPE,'VALE',IAVAL,NBRE,M,NRET)
C
         DO 3 J=1,NBRE
            WRITE (IMPRIM,200) NAME,M(IANUME+J-1)
            IF (NTYPE.EQ.5) THEN
               CALL LIBRDP(DM((IAVAL-1)/2+J))
            ELSE
               CALL LECTU1(NTYPE,M(IAVAL-1+J))
            END IF
    3    CONTINUE
      END IF
C
      WRITE (IMPRIM,120)
      CALL LIBENT(IMPRE)
      CALL BAVARD(IMPRE)
C
      CALL MODNO1(M,M,M,ICHOIX,M(IANUME),M(IACOOR),NAME,
     +            M(IAVAL),M(IAVAL),M(IAVAL),M(IAVAL),NFSD,NINOPE,
     +            NFSDS,NINOPS)
      CALL TUER('NUME',M)
      CALL TUER('COOR',M)
      CALL TUER('VALE',M)
      CLOSE (NFSD)
      CLOSE (NFSDS)
      END
