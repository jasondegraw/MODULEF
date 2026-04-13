      SUBROUTINE VALPRW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DES MODULES DE CALCULS DE VECTEURS ET VALEURS PROPRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER NOMFIC*72,NOMPRO*20
      DIMENSION M(*)
      DOUBLE PRECISION VAL,DM(*)
C
  100 FORMAT(1X,48('*')/' APPEL DES CALCULS',
     + ' DE VALEURS ET VECTEURS PROPRES '/1X,48('*')/)
  110 FORMAT(' %% REPONSE INCORRECTE')
  120 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)
  140 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')
  150 FORMAT(' -- LA METHODE DE LANCZO MODIFIE NE MARCHE PAS'/,
     +        '  -- CHOISIR UNE AUTRE METHODE  ')
C
      IMPRIM = IINFO('I')
C
      WRITE (IMPRIM,100)
C
 1    CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1).EQ.'C') THEN
         CALL CNVVAL(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF (NOMPRO(1:1).EQ.'E') THEN
 2       WRITE (IMPRIM,120)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT(NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         WRITE (IMPRIM,140)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
         CALL LIBENT(IEMETH)
         CALL LIBCAR(NOMFIC)
         NFMUAM = 17
         CALL LIBENT(NIMUAM)
         CALL TRUNIT(NFMUAM)
         CALL OUVRIS(NFMUAM,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LIBCAR(NOMFIC)
         IF (IEMETH.EQ.4) THEN
            NFATRI = 18
            CALL LIBENT(NIATRI)
            CALL TRUNIT(NFATRI)
            CALL OUVRIS(NFATRI,NOMFIC,'OLD,UNFORMATTED',0)
         ELSE
            NFMUAK = 18
            CALL LIBENT(NIMUAK)
            CALL TRUNIT(NFMUAK)
            CALL OUVRIS(NFMUAK,NOMFIC,'OLD,UNFORMATTED',0)
         ENDIF
C
         CALL LIBENT(ND)
         NFNDL1 = 0
         NINDL1 = 0
         IF (ND.EQ.0) THEN
            CALL LIBCAR(NOMFIC)
            NFNDL1 = 33
            CALL LIBENT(NINDL1)
            CALL TRUNIT(NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
            CALL INTNDL
         ENDIF
         NFBDCL = 0
         NIBDCL = 0
         CALL LIBENT(NCL)
         IF (NCL.EQ.1) THEN
            CALL LIBCAR(NOMFIC)
            NFBDCL = 16
            CALL LIBENT(NIBDCL)
            CALL TRUNIT(NFBDCL)
            CALL OUVRIS(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0)
         ENDIF
C
         CALL LIBCAR(NOMFIC)
         NFVVPR = 30
         CALL LIBENT(NIVVPR)
         CALL TRUNIT(NFVVPR)
         CALL OUVRIS(NFVVPR,NOMFIC,'UNFORMATTED',0)
C
C      APPEL DU MODULE DE CALCUL
C      -------------------------
         NTVVPR = 0
         NEBER  = 0
         IF (IEMETH.EQ.1) THEN
C
C      ITERATIONS INVERSES
C
             CALL LIBCAR(NOMFIC)
             NFVVPE = 31
             CALL LIBENT(NIVVPE)
             CALL TRUNIT(NFVVPE)
             CALL OUVRIS(NFVVPE,NOMFIC,'UNFORMATTED',0)
             NAPPRO = 0
             CALL TRUNIT(NFMUSA)
             CALL OUVRIR(NFMUSA,' ','SCRATCH,UNFORMATTED',0,IOSTAT)
             CALL ITEINV(M,NCL,NEBER,NAPPRO,NTAPRO,NFNDL1,NINDL1,NFBDCL,
     +                   NIBDCL,NFMUAK,NIMUAK,NFMUAM,NIMUAM,NFVVPE,
     +                   NIVVPE,NFVVPR,NIVVPR,NFMUSA)
             CLOSE (NFMUSA)
             CLOSE (NFMUAK)
             CLOSE (NFVVPE)
         ELSE IF (IEMETH.EQ.2) THEN
             WRITE (IMPRIM,150)
C
C     LANCZO MODIFIE
C
C             NFAUXA = 35
C             NFAUXB = 36
C             CALL LIBCAR(NOMFIC)
C             CALL TRUNIT(NFAUXA)
C             CALL OUVRIS(NFAUXA,NOMFIC,'UNFORMATTED',0)
C             CALL LIBCAR(NOMFIC)
C             CALL TRUNIT(NFAUXB)
C             CALL OUVRIS(NFAUXB,NOMFIC,'UNFORMATTED',0)
C             CALL LIBRSP(EIGMIN)
C             CALL LIBRSP(EIGMAX)
C             CALL LIBENT(NROOT)
C             CALL LANCMF(M,EIGMIN,EIGMAX,NCL,VATDLB,NFNDL1,NINDL1,
C     +                   NFBDCL NIBDCL,NFMUAK,NIMUAK,NFMUAM,NIMUAM,
C     +                   NFAUXA,NFAUXB,NFVVPR,NIVVPR,NTVVPR,NROOT)
C             CLOSE (NFAUXA)
C             CLOSE (NFAUXB)
         ELSE IF (IEMETH.EQ.3) THEN
C
C     LANCZO
C
             CALL LIBENT(NROOT)
C            CALL LIBRSP(VATDLB)
             CALL LIBRSP(TETA)
             CALL LANCZO(M,NROOT,NCL,TETA,NFNDL1,NINDL1,NFBDCL,
     +                   NIBDCL,NFMUAK,NIMUAK,NFMUAM,NIMUAM,NFVVPR,
     +                   NIVVPR,NTVVPR)
         ELSE IF (IEMETH.EQ.4) THEN
C
C     METHODE QR
C
             CALL LIBENT(NIVO)
             CALL LIBRSP(TETA)
             CALL QRMODU(M,NIVO,TETA,NCL,NFATRI,NIATRI,NFMUAM,NIMUAM,
     +                   NFNDL1,NINDL1,NFBDCL,NIBDCL,NFVVPR,NIVVPR,
     +                   NTVVPR)
         ELSE IF (IEMETH.EQ.5) THEN
C
C     SECANTE INVERSE
C
             CALL LIBENT(NROOT)
             IF (NROOT.EQ.0) THEN
                CALL LIBRSP(EIGMAX)
             ELSE
                EIGMAX = RINFO('GRAND')
             ENDIF
             CALL LIBRSP(TETA)
             CALL TRUNIT(NFMUSA)
             CALL OUVRIR(NFMUSA,' ','SCRATCH,UNFORMATTED',0,IOSTAT)
             CALL SECINV(M,NROOT,EIGMAX,NCL,NEBER,TETA,NFNDL1,NINDL1,
     +                   NFBDCL,NIBDCL,NFMUAK,NIMUAK,NFMUAM,NIMUAM,
     +                   NFVVPR,NIVVPR,NTVVPR,NVALPO,NFMUSA)
             CLOSE (NFMUSA)
             CLOSE (NFMUAK)
          ELSE IF (IEMETH.EQ.6) THEN
C
C     SOUS-ESPACE
C
             NOSTRA = 0
             CALL LIBRSP(EIGMIN)
             CALL LIBRSP(EIGMAX)
             CALL LIBRSP(TETA)
             CALL LIBENT(NEXVEC)
             CALL SSPACE(M,EIGMIN,EIGMAX,NEBER,TETA,NCL,NOSTRA,NMAMA,
     +                   NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUAK,NIMUAK,
     +                   NFMUAM,NIMUAM,NFVVPR,NIVVPR,NTVVPR,NROOT,
     +                   NVALPO,NEXVEC)
         ELSE
            STOP
         ENDIF
         CLOSE (NFDATA)
         IF (ND.EQ.0) CLOSE (NFNDL1)
         IF (NCL.EQ.1) CLOSE (NFBDCL)
         CLOSE (NFMUAM)
         IF (IEMETH.EQ.4) THEN
             CLOSE (NFATRI)
         ELSE
             CLOSE (NFMUAK)
         ENDIF
         CLOSE (NFVVPR)
         CALL LIBCOM('RETOUR')
      ELSE IF (NOMPRO(1:1).EQ.'F') THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      ENDIF
      GOTO 1
      END
