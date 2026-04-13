      SUBROUTINE RETRIN(M,NFNOPE,NINOPE,NFNOPS,NINOPS,NAUXI,N,NBFRON,
     +                  NNFRON,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RETRIANGULATION D'UN MAILLAGE EN N**NDIM ELEMENTS
C  ---  (SEGMENTS,TRIANGLES,QUADRANGLES,TETRAEDRES,PENTAEDRES,HEXAEDRES)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M       : LE SUPER TABLEAU
C  NF(NI)NOPE(S) : FICHIER ET NIVEAU DE LA S.D.E. (S.) NOPO
C  NAUXI   : SANS EFFET
C  N       : FACTEUR DE SUBDIVISION
C  NBFRON  : NOMBRE DE FRONTIERES A PROJETER
C  NNFRON  : TABLEAU DES NUMEROS DE FRONTIERE A PROJETER
C  FFRONT  : FONCTION DE PROJECTION A FOURNIR PAR L'UTILISATEUR (2D)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  :  PL. GEORGE F.PISTRE  INRIA  JANVIER 1989
C  ...................................................................
      LOGICAL FONINT
      EXTERNAL FFRONT
      DIMENSION M(*),NZNOPO(19),NZGEOM(25),NNFRON(*)
      INTEGER NOP2(27)
      CHARACTER*4 NOMTAB,CHAR4
      COMMON /TRAVA1/ NTITRE(20),NETC(13)
      COMMON /COLDEB/ NPGROS,NPARET,NPFACE,NPINT
      EQUIVALENCE (NZNOPO(1),NENOPO)
 1000 FORMAT (' ',78('&'),/,' MODULE RETRIN : ',20A4,/,' ',78('&'))
 1001 FORMAT (' ',78('&'),/,' FIN DU MODULE RETRIN '/' ',78('&'))
 1003 FORMAT(' %% ERREUR RETRIN : POINTS ET NOEUDS NE COINCIDENT PAS.')
 1004 FORMAT(' %% ERREUR RETRIN : NIVEAUX IDENTIQUES : ',I6,' ET ',I6 )
 1005 FORMAT(' %% ERREUR RETRIN : PARAMETRE DE DECOUPE : ',I6)
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      IF ( IMPRE .NE. 0 ) WRITE(IMPRIM,1000) NTITRE
C
C     ------   PREPARATION EN VUE DE LA SAUVEGARDE   ------
      IF ( NINOPS .EQ. NINOPE ) THEN
          WRITE (IMPRIM,1004) NINOPE,NINOPS
          CALL TILT
      END IF
      CALL TUERSD(M,'NOPO',NINOPS,0)
C
      NPGROS = 0
      NPARET = 0
      NPFACE = 0
      NPINT  = 0
C
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPO,ICNOPO)
      IANOP2 = M( ICNOPO + 8 )
      NCOPNP = M(IANOP2+3)
      NE     = M(IANOP2+4)
      NDIMES = M(IANOP2)
      NEF    = M(IANOP2+13)
C      NP     = M(IANOP2+21)
C
      IF (NCOPNP .EQ. 0) THEN
         WRITE (IMPRIM,1003)
         STOP
      END IF
      IF (N .LE. 0) THEN
         WRITE (IMPRIM,1005) N
         STOP
      END IF
C     ----------------------------------------------------------------
C     ------                   NOPO ==> GEOM                    ------
C     ----------------------------------------------------------------
      NCCF   = 0
      NFGEOM = 0
      NIGEOM = NINOPE
      CALL BAVARD(0)
      CALL NOPGEO(M,NFNOPE,NINOPE,NFGEOM,NIGEOM,NCCF)
      CALL BAVARD(IMPRE)
C
      CALL SDREST(M,'GEOM',NFGEOM,NIGEOM,NZGEOM,25,NCGEOM,ICGEOM)
      IA2 = M( ICGEOM + 8  )
      IA3 = M( ICGEOM + 11 )
      IA4 = M( ICGEOM + 14 )
      IA5 = M( ICGEOM + 17 )
      IA6 = M( ICGEOM + 20 )
      IA7 = M( ICGEOM + 23 )
C     ----------------------------------------------------------------
C     ------                CALCUL DES RESSOURCES               ------
C     ----------------------------------------------------------------
      NBS1  = M( IA2 + 1 )
      NA1   = M( IA2 + 2 )
      NBGRO = M( IA2 + 4 )
      NFS   = M( IA2 + 3 )
      NES   = NE
      NPO   = N - 1
      LARET = NPO + 5
      LPOIN = NE*NPO*NPO*NPO*(NDIMES-2) + NFS*NPO*NPO + NA1*NPO + NBS1
      LFACE = NPO*NPO + 7
      NBSUB = NPO + 1
      LVOL  = NE * (NBSUB**NDIMES)
C     ----------------------------------------------------------------
C     ------            CONSTRUCTION DES TABLEAUX               ------
C     ----------------------------------------------------------------
      LONG   = NES * 11
      CALL READRE(1,'TELG',IAELG,LONG,M,IRET)
      LONG   = 2 * NA1 * LARET
      CALL READRE(1,'TARG',IARET,LONG,M,IRET)
      LONG   = NFS * LFACE
      CALL READRE(1,'TFAG',IAFAG,LONG,M,IRET)
      LONG   = 4*NFS
      CALL READRE(1,'ARFA',IAARFA,LONG,M,IRET)
      LONG   = 6*NES
      CALL READRE(1,'FAVO',IAFAVO,LONG,M,IRET)
      NUMERO = NBS1 + 1
      CALL RETCOL(M,M(IA3),M(IA4),M(IA5),
     +            M(IAELG),NBGRO,M(IAFAVO),M(IAARFA),NBS1,M(IARET),NA1,
     +            M(IAFAG),NFS,NUMERO,NPO,IMPRE)
      DO 1 I=3,6
         NOMTAB = CHAR4(NZGEOM( 3*I - 1))
         CALL TUER(NOMTAB,M)
    1 CONTINUE
C     ----------------------------------------------------------------
C     ------      COORDONNEES DES POINTS                        ------
C     ------      ET DES POINTS SUR LES ARETES                  ------
C     ----------------------------------------------------------------
      LONG   = 3 * LPOIN
      CALL READRE(2,'TPOG',IAN4,LONG,M,IRET)
      CALL RETARE(M,NBS1,M(IARET),NA1,M(IA6),M(IAN4),NDIMES,
     +            NBFRON,NNFRON,FONINT,FFRONT)
      I = 7
      NOMTAB = CHAR4(NZGEOM( 3*I - 1))
      CALL TUER(NOMTAB,M)
C     ----------------------------------------------------------------
C     ------      COORDONNEES DES POINTS INTERNES DES FACES     ------
C     ----------------------------------------------------------------
      CALL COLCFA(M(IAFAG),NFS,M(IAARFA),M(IARET),NA1,M(IAN4),IMPRE)
C     ----------------------------------------------------------------
C     ------               DECOUPAGE DES ELEMENTS               ------
C     ------         ET GENERATION DES POINTS INTERNES          ------
C     ----------------------------------------------------------------
      LONG   = 3*LARET*LARET*LARET
      CALL READRE(1,'MATR',IAMAT,LONG,M,IRET)
      LONG   = 36*LVOL
      CALL READRE(1,'ELEM',IAELEM,LONG,M,IRET)
      LONG   = LVOL
      CALL READRE(1,'NCGE',IANCGE,LONG,M,IRET)
      CALL COLDEC(M(IAELG),NDIMES,NBGRO,M(IAFAVO),M(IAARFA),M(IA7),
     +            NBS1,M(IARET),NA1,M(IAFAG),NFS,NUMERO,M(IAMAT),
     +            M(IAN4),NOP2,M(IANCGE),M(IAELEM),NES,IMPRE)
      CALL TUERSD(M,'GEOM',NIGEOM,1)
      LONG   = NES
      CALL READRE(1,'NCGE',IANCGE,LONG,M,IRET)
      CALL TUER('MATR',M)
      CALL TUER('TARG',M)
      CALL TUER('COAR',M)
      CALL TUER('TELG',M)
      CALL TUER('TFAG',M)
      CALL TUER('COFA',M)
      CALL TUER('FAVO',M)
      CALL TUER('ARFA',M)
C     ----------------------------------------------------------------
C     ------                  LA S.D. NOPO                      ------
C     ----------------------------------------------------------------
      IF ( NDIMES .EQ. 2 ) THEN
         NOP2(14) = N*(NEF+10)
      ELSE
         NOP2(14) = N*N*NEF
      ENDIF
      CALL COLNOP(M,M,NFNOPS,NINOPS,NFNOPE,NINOPE,NCNOPO,ICNOPO,
     +            NOP2,M(IANCGE),M(IAELEM),NES,M(IAN4),NDIMES)
      CALL TUER('ELEM',M)
      CALL TUER('NCGE',M)
      CALL TUER('TPOG',M)
      IF ( IMPRE .NE. 0 ) WRITE(IMPRIM,1001)
      END
