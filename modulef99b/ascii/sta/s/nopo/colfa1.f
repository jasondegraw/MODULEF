      SUBROUTINE COLFA1(M,NFGEOM,NIGEOM,ARETG,CODA1,CODA2,NA,NTNRS,NP,
     +         NTFR,NBFR,NUMERO,IADRE,CODEF,NF,TABFAG,FAVO,ARFA,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TRAITER LES SUPER ELEMENTS DONNES  ( S.P. DE COLIB2 1989 )
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --
C         NP     : NOMBRE DE SOMMETS GROSSIERS
C         NA     : NOMBRE D'ARETES DONNEES
C         NF     : NOMBRE DE FACES
C         ARETG  : LE TABLEAU GENERAL DES ARETES
C         CODA1  : CODAGE DES ARETES : RANG
C         CODA2  : CODAGE DES ARETES : VALEUR
C         CODEF  : HCODE DES FACE
C         NTFR   : TABLEAU DES FACES REFERENCEES
C         NBFR   : NOMBRE DE TELLE FACE
C         NTNRS  : REFERENCE DES POINTS GROSSIERS
C         NUMERO : PREMIER NUMERO LIBRE POUR LES NOEUDS
C         IADRE  : TABLEAU D'ADRESSES TEMPORAIRE
C     OUT :
C     --- TABFAG : TABLEAU GENERAL DES FACES GROSSIERES A DECOUPER
C         NF     : MIS A JOUR
C         ARFA   : POINTEUR FACES    --> ARETES
C         FAVO   : POINTEUR ELEMENTS --> FACES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .................................................................
      PARAMETER ( LONG = 1000 ,LCODE = 100 )
      INTEGER IS(LONG)
      INTEGER M(*),CODE,SOMME,PT,EGAL
      INTEGER ARETG(NA,*),NTNRS(*),NTFR(6,*)
      INTEGER TABFAG(*),FAVO(6,*),ARFA(4,*)
      INTEGER IADRE(*),CODEF(*),HCODE(0:LCODE)
      INTEGER CODA1(NA),CODA2(NA),NDEC(4),ISOM(4)
      COMMON / ALGEOM / NZGEOM(25)
      COMMON / COLDEB / NPGROS,NPARET,NPFACE,NPINT
      CHARACTER*72 NOMFIC
C
  100 FORMAT(/' ************************************************** '/
     +        ' ** COLFA1 : TABLEAU DES ',I6,' FACES GROSSIERES ** '/
     +        ' ************************************************** '/)
  101 FORMAT(' *  FACE  *  NCGE  *   REF  *   NPINT *  LISTE SOMMETS ',
     +       'PUIS NOEUDS ')
  103 FORMAT(8I9/(24X,8I6))
  105 FORMAT(/' ** COLFA1 : CONNECTION ENTRE LES ',I6,' FACES ET ',
     +        ' LEURS ARETES ** '/)
  104 FORMAT(' FACE   ',I6,' :  ..  ARETES : ',4I9)
  106 FORMAT(/' ** COLFA1 : CONNECTION ENTRE LES ',I6,' VOLUMES ET ',
     +        ' LEURS FACES ** '/)
  107 FORMAT(' VOLUME ',I6,' :  ..  FACES : ',6I9)
  200 FORMAT(' %% COLFA1 : POUR ',I6,' ARETES DONNEES , IL Y EN A ',I6)
  210 FORMAT(' ** COLFA1 : WARNING , LA FACE DONNEE ',I6,
     +       ' ( TABLEAU NTFR ) N''EXISTE PAS DANS CE MAILLAGE')
C
      IMPRIM = IINFO('IMPRIMANTE')
C     ---------------------------------------------------------------
C     ------   RESTAURER LA S.D.  GEOM GROSSIERE ( REFERENCE A 0 ) --
C     ---------------------------------------------------------------
      CALL SDREST(M,'GEOM',NFGEOM,NIGEOM,NZGEOM,25,NCGEOM,ICGEOM)
C     ---------------------------------------------------------------
C     ------   CONSTRUIRE UN GEOM COMPLET ET LE TABLEAU DES FACES ---
C     ------   LA S.D. GEOM CONTIENT LE MAILLAGE GROSSIER      ------
C     ---------------------------------------------------------------
      IA2 = NZGEOM(9)
      IA3 = NZGEOM(12)
      IA4 = NZGEOM(15)
      IA5 = NZGEOM(18)
      IA7 = NZGEOM(24)
C
      NBARE = M( IA2 + 2 )
      IF ( NBARE .NE. NA ) THEN
         WRITE (IMPRIM,200) NA,NBARE
      END IF
      NBFAC = M( IA2 + 3 )
      NBVOL = M( IA2 + 4 )
      NF    = NBFAC
C     ---------------------------------------------------------------
C     ------               TRAITEMENT DES FACES                ------
C     ---------------------------------------------------------------
      IA = IA4
C     HC***HC
      DO 1 I=0,LCODE
         HCODE(I) = 0
    1 CONTINUE
C     HC***HC
      DO 10 I=1,NF
C         NUMGLO = M( IA )      OPTIM
         NBAR   = ABS( M( IA + 1 ) )
         NCGE   = NBAR
C
         K      = 1
         TABFAG(NF*(K-1) + I ) =  NCGE
C
         ARFA(4,I) = 0
         ISOM(4)   = 0
         DO 2 K=1,NBAR
            IS(K) = M( IA + 1 + K )
            ISIG = 1
            IF ( IS(K) .LT. 0 ) ISIG = - 1
            IAR  = ABS( IS(K) )
            IEX1 = ABS( M( IA5 + 3*(IAR-1)     ))
            IEX2 = M( IA5 + 3*(IAR-1) + 1 )
            IF ( ISIG .EQ. 1 ) THEN
               ISOM(K) = IEX1
            ELSE
               ISOM(K) = IEX2
            END IF
            INVG = 1
            IF ( IEX2 .LT. IEX1 ) THEN
               IEXI = IEX2
               IEX2 = IEX1
               IEX1 = IEXI
               INVG = - 1
            END IF
            CODE    = ( NP + 1 ) * IEX1 + IEX2
            CALL RECCOD(CODA1,CODA2,NA,CODE,KAR)
            ARFA(K,I) = INVG * ISIG  * KAR
            NDEC(K)   = ARETG(KAR,4)
    2    CONTINUE
C        HC***HC
         SOMME = ISOM(1) + ISOM(2) + ISOM(3) + ISOM(4)
         SOMME = MOD(SOMME,LCODE+1)
         CODEF(I)     = HCODE(SOMME)
         HCODE(SOMME) = I
C        HC***HC
         IA        = IA + 2 + NBAR
         IADRE(I)  = IA
         IA        = IA + 1
C
         K     = 2
         IREF  = 0
         TABFAG(NF*(K-1) + I ) =  IREF
C
         K     = 3
         NPINT = 0
         IF ( NCGE .EQ. 3 ) THEN
            NPINT = NDEC(1) * ( NDEC(1) - 1 ) / 2
         ELSE IF ( NCGE .EQ. 4 ) THEN
            NPINT = NDEC(1) * NDEC(2)
         END IF
         TABFAG(NF*(K-1) + I ) =  NPINT
C
         CALL TRI4(ISOM,IS)
         DO 5 K=4,7
            TABFAG(NF*(K-1) + I ) =  IS(K-3)
    5    CONTINUE
C
         DO 6 K=8,7+NPINT
            TABFAG(NF*(K-1) + I ) =  NUMERO
            NUMERO = NUMERO + 1
    6    CONTINUE
   10 CONTINUE
C
      NPFACE = NUMERO - 1
C
      DO 20 I=1,NBFR
         NCGEF = NTFR(2,I)
         ISOM(4) = 0
         DO 21 J=1,NCGEF
            ISOM(J) = NTFR(2+J,I)
   21    CONTINUE
         SOMME = ISOM(1) + ISOM(2) + ISOM(3) + ISOM(4)
         SOMME = MOD(SOMME,LCODE+1)
         PT    = HCODE(SOMME)
   22    CONTINUE
         IF ( PT .NE. 0 ) THEN
            CALL FEGALE(ISOM,TABFAG,NF,PT,EGAL)
            IF ( EGAL .EQ. 1 ) THEN
               IREF = NTFR(1,I)
               M( IADRE(PT)   ) = IREF
               TABFAG(NF + PT ) =  IREF
               GO TO 20
            END IF
            PT = CODEF(PT)
            GO TO 22
         END IF
         WRITE (IMPRIM,210) I
   20 CONTINUE
C     ---------------------------------------------------------------
C     ------               TRAITEMENT DES ARETES               ------
C     ---------------------------------------------------------------
      DO 30 I=1,NBARE
         IEX1 = ABS( M( IA5 + 3*(I-1)     ))
         IEX2 = M( IA5 + 3*(I-1) + 1 )
         IF ( IEX2 .LT. IEX1 ) THEN
            IEXI = IEX2
            IEX2 = IEX1
            IEX1 = IEXI
         END IF
         CODE    = ( NP + 1 ) * IEX1 + IEX2
         CALL RECCOD(CODA1,CODA2,NA,CODE,KAR)
         IREF = ARETG(KAR,5)
         M( IA5 + 3*(I-1) + 2 ) = IREF
   30 CONTINUE
C     -----    TRAITEMENT DES POINTS  ------
      DO 40 I=1,NP
         M( IA7 + I - 1 ) = NTNRS(I)
   40 CONTINUE
C     ---------------------------------------------------------------
C     ------               TRAITEMENT DES VOLUMES              ------
C     ---------------------------------------------------------------
      IA = IA3
      DO 50 I=1,NBVOL
         NBFE = M( IA )
         IA   = IA + 1
         DO 51 J=1,6
            FAVO(J,I) = 0
   51    CONTINUE
         DO 52 J=1,NBFE
            IPF =  ABS( M( IA ) )
            IA  = IA + 1
            FAVO(J,I) = M( IA4 + IPF - 1 )
   52    CONTINUE
         IA = IA + 1
   50 CONTINUE
C     -----             SAUVEGARDE  (DEBUG)                    ------
      NFGEOM = 0
      IF ( IMPRE .EQ. -10 ) THEN
         CALL TRUNIT(NFGEOM)
         NOMFIC = 'COLIB2.DEBUG.GEOM'
         CALL OUVRIS(NFGEOM,NOMFIC,'UNKNOWN,UNFORMATTED',2000000)
      END IF
      CALL SDSAUV(M,'GEOM',NFGEOM,NIGEOM,NZGEOM,25,NCGEOM,ICGEOM,NMOSD)
      NOPT = 1
      CALL TUERSD(M,'GEOM',NIGEOM,NOPT)
C
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,100) NF
         WRITE (IMPRIM,101)
         DO 80 I=1,NF
            NB = TABFAG(NF*(3-1) + I ) + 7
            WRITE (IMPRIM,103) I,(TABFAG(NF*(K-1)+I),K=1,NB)
   80    CONTINUE
         WRITE (IMPRIM,101)
         WRITE (IMPRIM,105) NF
         DO 81 I=1,NF
            WRITE (IMPRIM,104) I,(ARFA(K,I),K=1,4)
   81    CONTINUE
         WRITE (IMPRIM,106) NBVOL
         DO 82 I=1,NBVOL
            WRITE (IMPRIM,107) I,(FAVO(K,I),K=1,6)
   82    CONTINUE
      END IF
      END
