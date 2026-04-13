      SUBROUTINE RETCOL(M,GEO3,GEO4,GEO5,TABELG,NBGRO,FAVO,ARFA,NP,
     +                  ARETG,NA,TABFAG,NF,NUMERO,NPO,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CONSTRUIRE LES TABLEAUX TABELG,... A PARTIR DE GEO*
C     ---   ( S.P. DE RETRIN 1989 )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --
C         GEO*   : TABLEAU * DE LA S.D. GEOM
C         NBGRO  : NOMBRE D'ELEMENTS GROSSIERS
C         NP     : NOMBRE DE SOMMETS GROSSIERS
C         NA     : NOMBRE D'ARETES DONNEES
C         NF     : NOMBRE DE FACES
C         NUMERO : PREMIER NUMERO LIBRE
C         NPO    : NOMBRE DE POINTS PAR ARETE ( HORS EXTREMITES )
C     OUT :
C     --- TABFAG : TABLEAU GENERAL DES FACES GROSSIERES A DECOUPER
C         TABELG : LE TABLEAU GENERAL DES ELEMENTS
C         ARETG  : LE TABLEAU GENERAL DES ARETES
C         ARFA   : POINTEUR FACES    --> ARETES
C         FAVO   : POINTEUR ELEMENTS --> FACES
C         XYZG   : LES COORDONNEES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1989
C     .................................................................
      INTEGER M(*)
      INTEGER GEO3(*),GEO4(*),GEO5(*)
      INTEGER ARETG(NA,*),TABELG(NBGRO,*),TABFAG(NF,*)
      INTEGER FAVO(6,*),ARFA(4,*),IPFA(6),JSOM(4),IS(4)
      INTEGER NPTET(3,4),NPPEN(3,6),NPHEX(3,8)
      EXTERNAL INTER3
      COMMON / COLDEB / NPGROS,NPARET,NPFACE,NPINT
      DATA NPTET  / 1,2,3, 1,3,4, 1,2,4, 2,3,4 /
      DATA NPPEN  / 1,2,3, 1,3,5, 1,2,5, 2,3,4, 3,4,5, 2,4,5 /
      DATA NPHEX  / 1,2,3, 1,3,5, 1,5,6, 1,2,6, 2,3,4, 3,4,5, 4,5,6,
     +              2,4,6 /
C
  100 FORMAT(/' ****************************************************'/
     +        ' ** RETCOL : TABLEAU DES ',I6,' ELEMENTS GROSSIERS **'/
     +        ' ****************************************************'/)
  101 FORMAT(' *   NE   *  TYPE  *  DECOUPE  *  NDSD  *  SOMMETS ')
  103 FORMAT(4I9,1X,4(I6)/55X,4(I6))
  200 FORMAT(/' ************************************************* '/
     +        ' ** RETCOL : TABLEAU GENERAL DES ',I6,' ARETES  ** '/
     +        ' ************************************************* '/)
  201 FORMAT(' *   NA   *   IEX1  *   IEX2  * DECOUPE ',
     +       '*  NBRE  *  REF  *   LISTE  ')
  202 FORMAT(6I9,1X,5(I6))
  300 FORMAT(/' ************************************************** '/
     +        ' ** RETCOL : TABLEAU DES ',I6,' FACES GROSSIERES ** '/
     +        ' ************************************************** '/)
  301 FORMAT(' *  FACE  *  NCGE  *   REF  *   NPINT *  LISTE SOMMETS ',
     +       'PUIS NOEUDS ')
  303 FORMAT(8I9/(24X,8I6))
  305 FORMAT(/' ** RETCOL : CONNECTION ENTRE LES ',I6,' FACES ET ',
     +        ' LEURS ARETES ** '/)
  304 FORMAT(' FACE   ',I6,' :  ..  ARETES : ',4I9)
  306 FORMAT(/' ** RETCOL : CONNECTION ENTRE LES ',I6,' VOLUMES ET ',
     +        ' LEURS FACES ** '/)
  307 FORMAT(' VOLUME ',I6,' :  ..  FACES : ',6I9)
C       
      NPGROS = NP
      IMPRIM = IINFO('IMPRIMANTE')
C      INTER = 1
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,100) NBGRO
         WRITE (IMPRIM,101)
      ENDIF
C     ------------------------------------------------------------------
C     ------              LES ELEMENTS GROSSIERS                  ------
C     ------              TABELG ET FAVO                          ------
C     ------------------------------------------------------------------
      IA3 = 0
      DO 6 IEL=1,NBGRO
         IA3 = IA3 + 1
         NBFE = GEO3(IA3)
         DO 4 I=1,NBFE
            IA3 = IA3 + 1
            IAF = GEO3(IA3)
            IPFA(I) = IAF
            FAVO(I,IEL) = GEO4(ABS(IAF))
            IAF = ABS(IAF)
            IAF = IAF + 1
            NBRAR = ABS( GEO4(IAF) )
            IF ( I .EQ. 1 ) THEN
               NCGE = 0
               IF ( NBFE .EQ. 1 ) THEN
                  IF ( NBRAR .EQ. 1 ) THEN
                     NCGE = 2
                  ELSEIF ( NBRAR .EQ. 3 ) THEN
                     NCGE = 3
                  ELSEIF ( NBRAR .EQ. 4 ) THEN
                     NCGE = 4
                  ENDIF
               ELSEIF ( NBFE .EQ. 4 ) THEN
                  NCGE = 5
               ELSEIF ( NBFE .EQ. 5 ) THEN
                  NCGE = 6
               ELSEIF ( NBFE .EQ. 6 ) THEN
                  NCGE = 7
               ENDIF
               TABELG(IEL,1) = NCGE
               TABELG(IEL,2) = NCGE
            ENDIF
    4    CONTINUE
         IF ( NBFE .LT. 6 ) THEN
            DO 5 I=NBFE+1,6
                 FAVO(I,IEL) = 0
    5       CONTINUE
         ENDIF
         IA3  = IA3 + 1
         NDSD = GEO3(IA3)
         TABELG(IEL,3) = NDSD
C
         NPEL = NBSOME(NCGE)
         IF ( NCGE .EQ. 2 ) THEN
               NUAGLO = ABS( GEO4( IPFA(1) + 2 ) )
               ISOM = ABS(GEO5(3*(NUAGLO-1)+1))
               TABELG(IEL,4) = ISOM
               ISOM = ABS(GEO5(3*(NUAGLO-1)+2))
               TABELG(IEL,5) = ISOM
         ELSEIF ( NCGE .LE. 4 ) THEN
            DO 50 I=1,NBRAR
               NUAGLO = GEO4( IPFA(1) + I + 1 )
               IF ( NUAGLO .GT. 0 ) THEN
                  ISOM = ABS(GEO5(3*(NUAGLO-1)+1))
               ELSE
                  ISOM = ABS(GEO5(3*(-NUAGLO-1)+2))
               ENDIF
               TABELG(IEL,3+I) = ISOM
   50       CONTINUE
         ELSEIF ( NCGE .EQ. 5 ) THEN
            DO 55 I=1,NPEL
               ISOM = INTER3(IPFA(NPTET(1,I)), IPFA(NPTET(2,I)),
     +                       IPFA(NPTET(3,I)), GEO4,GEO5 )
               TABELG(IEL,3+I) = ISOM
   55       CONTINUE
         ELSEIF ( NCGE .EQ. 6 ) THEN
            DO 56 I=1,NPEL
               ISOM = INTER3(IPFA(NPPEN(1,I)), IPFA(NPPEN(2,I)),
     +                       IPFA(NPPEN(3,I)), GEO4,GEO5 )
               TABELG(IEL,3+I) = ISOM
   56       CONTINUE
         ELSEIF ( NCGE .EQ. 7 ) THEN
            DO 57 I=1,NPEL
               ISOM = INTER3(IPFA(NPHEX(1,I)), IPFA(NPHEX(2,I)),
     +                       IPFA(NPHEX(3,I)), GEO4,GEO5 )
               TABELG(IEL,3+I) = ISOM
   57       CONTINUE
         ENDIF
         IF ( IMPRE .LT. 0 ) THEN
            WRITE (IMPRIM,103) IEL,(TABELG(IEL,J),J=1,NPEL+3)
         ENDIF
    6 CONTINUE
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,101)
      ENDIF
C     ------------------------------------------------------------------
C     ------              LES ARETES GROSSIERES                   ------
C     ------              ARETG                                   ------
C     ------------------------------------------------------------------
C      INTER = 1
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,200) NA
         WRITE (IMPRIM,201)
      ENDIF
      DO 16 INA=1,NA
         IEX1 = ABS( GEO5( 3*(INA-1) + 1 ) )
         IEX2 = GEO5( 3*(INA-1) + 2 )
         NREF = GEO5( 3*(INA-1) + 3 )
         ARETG(INA,1) = MIN( IEX1,IEX2 )
         ARETG(INA,2) = MAX( IEX1,IEX2 )
         ARETG(INA,3) = 0
         ARETG(INA,4) = NPO
         ARETG(INA,5) = NREF
         DO 11 I=1,NPO
            ARETG(INA,5+I) = NUMERO
            NUMERO = NUMERO + 1
   11    CONTINUE
         IF ( IMPRE .LT. 0 ) THEN
            WRITE (IMPRIM,202) INA,(ARETG(INA,J),J=1,NPO+5)
         ENDIF
   16 CONTINUE
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,201)
      ENDIF
      NPARET = NUMERO - 1
C     ------------------------------------------------------------------
C     ------              LES FACES GROSSIERES                    ------
C     ------              TABFAG ET ARFA                          ------
C     ------------------------------------------------------------------
      IA4 = 0
      DO 26 IFA=1,NF
         NBRAR  = GEO4(IA4+2)
         NCGE   = ABS(NBRAR)
         TABFAG(IFA,1) = NCGE
         JSOM(4) = 0
         IA4 = IA4 + 2
         DO 21 I=1,NCGE
            IA4 = IA4 + 1
            NUAGLO = GEO4(IA4)
            ISIG = 1
            IF ( NUAGLO .LT. 0 ) ISIG = -1
            IAR = ABS( NUAGLO )
            IEX1 = ABS( GEO5( 3*(IAR-1) + 1 ) )
            IEX2 = GEO5( 3*(IAR-1) + 2 )
            IF ( ISIG .EQ. 1 ) THEN
               JSOM(I) = IEX1
            ELSE
               JSOM(I) = IEX2
            ENDIF
            ARFA(I,IFA) = NUAGLO
   21    CONTINUE
         CALL TRI4(JSOM,IS)
         DO 22 K=4,7
            TABFAG(IFA,K) =  IS(K-3)
   22    CONTINUE
         IA4  = IA4 + 1
         NREF = GEO4(IA4)
         TABFAG(IFA,2) = NREF
         NPINT = 0
         IF ( NCGE .EQ. 3 ) THEN
            NPINT = NPO * ( NPO - 1 ) / 2
         ELSEIF ( NCGE .EQ. 4 ) THEN
            NPINT = NPO * NPO
         ENDIF
         TABFAG(IFA,3) = NPINT
         DO 23 K=8,7+NPINT
            TABFAG(IFA,K) =  NUMERO
            NUMERO = NUMERO + 1
   23    CONTINUE
   26 CONTINUE
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,300) NF
         WRITE (IMPRIM,301)
         DO 80 I=1,NF
            NB = TABFAG(I,3 ) + 7
            WRITE (IMPRIM,303) I,(TABFAG(I,K),K=1,NB)
   80    CONTINUE
         WRITE (IMPRIM,301)
         WRITE (IMPRIM,305) NF
         DO 81 I=1,NF
            WRITE (IMPRIM,304) I,(ARFA(K,I),K=1,4)
   81    CONTINUE
         WRITE (IMPRIM,306) NBGRO
         DO 82 I=1,NBGRO
            WRITE (IMPRIM,307) I,(FAVO(K,I),K=1,6)
   82    CONTINUE
      ENDIF
      NPFACE = NUMERO - 1
      END
