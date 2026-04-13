      SUBROUTINE COLFAC(M,XM,TABELG,NP,NE,ARETG,CODA1,CODA2,NA,XYZG,
     +                  NTNRS,NTFR,NBFR,NUMERO,NF,CODEF,TABFAG,FAVO,
     +                  ARFA,IADRE,IAREFS,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TRAITER LES SUPER ELEMENTS DONNES  ( S.P. DE COLIB2 1989 )
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  TABELG : TABLEAU GENERAL DES ELEMENTS GROSSIERS A DECOUPER
C         NE     : NOMBRE D'ELEMENTS GROSSIERS DONNES
C         NP     : NOMBRE DE SOMMETS GROSSIERS
C         NA     : NOMBRE D'ARETES DONNEES
C         NF     : NOMBRE DE FACES
C         ARETG  : LE TABLEAU GENERAL DES ARETES
C         CODA1  : CODAGE DES ARETES : RANG
C         CODA2  : CODAGE DES ARETES : VALEUR
C         CODEF  : HCODE DES FACES
C         NTFR   : TABLEAU DES FACES REFERENCEES
C         NBFR   : NOMBRE DE TELLE FACE
C         NTNRS  : REFERENCE DES POINTS GROSSIERS
C         NUMERO : PREMIER NUMERO LIBRE POUR LES NOEUDS
C         XYZG(3,*) : COORDONNEES ( TABLEAU GENERAL )
C     OUT :
C     --- TABFAG : TABLEAU GENERAL DES FACES GROSSIERES A DECOUPER
C            TABFAG(I,1)     :  NCGE
C            TABFAG(I,2)     :  REFERENCE
C            TABFAG(I,3)     :  NOMBRE DE POINTS ( HORS SOMMETS )
C            TABFAG(I,4:..)  :  SOMMETS ORDONNES
C            TABFAG(I,..:..) :  LISTE DES NOEUDS ( ORDONNEE )
C         ARFA   : ARETES DES FACES
C         FAVO   : FACES DES VOLUMES
C         NF     : MIS A JOUR
C         XYZG(3,*) : LES COORDONNEES FINALES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .................................................................
      INTEGER M(*)
      REAL    XM(*)
      INTEGER TABELG(NE,*),ARETG(NA,*),NTNRS(*),NTFR(6,NBFR)
      INTEGER TABFAG(*),FAVO(*),ARFA(*)
      INTEGER CODA1(NA),CODA2(NA),CODEF(*),IADRE(*),LISTE(1)
      INTEGER NUMINT(100)
      REAL    XYZG(3,*)
C     ---------------------------------------------------------------
C     ------   CONSTRUIRE UN NOPO GROSSIER ( REFERENCE A 0 )   ------
C     ---------------------------------------------------------------
      NDIM = 3
      LONG = MAX(10*NE,6*NBFR)
      CALL READRE(1,'DESC',IADESC,LONG,M,IRET)
      LONG = MAX(12*NE,NP)
      CALL READRE(1,'REFS',IAREFS,LONG,M,IRET)
      IA1  = IADESC
      DO 2 J=1,NE
         NCGE = TABELG(J,1)
         M(IA1    )  = NCGE
         NDSD = TABELG(J,3)
         M(IA1 + 1 ) = NDSD
         NBSOM = NBSOME(NCGE)
         DO 1 K=1,NBSOM
            M(IA1 + 1 + K ) = TABELG(J,3+K)
    1    CONTINUE
         IA1 = IA1 + 2 + NBSOM
    2 CONTINUE
      CALL READRE(2,'COOR',IACOOR,3*NP,M,IRET)
      DO 3 J=1,NP
         XM( IACOOR + 3 * ( J - 1 )     ) = XYZG(1,J)
         XM( IACOOR + 3 * ( J - 1 ) + 1 ) = XYZG(2,J)
         XM( IACOOR + 3 * ( J - 1 ) + 2 ) = XYZG(3,J)
    3 CONTINUE
      NFNOPO = 0
CCCC      NINOPO = 0
      CALL NIVLIB(M,'NOPO',NINOPO,1)
      IMPREC = IMPRE
      IMPRE  = 0
      CALL BAVARD(IMPRE)
      IMPRE  = IMPREC
      CALL CONOPO(M,M,NDIM,NE,NP,IADESC,IAREFS,IAREFS,IAREFS,IACOOR,
     &            NFNOPO,NINOPO)
C     --- V90 : RENDRE CONTINUE LA NUMEROTATION DES SOMMETS :
C     --- ETAPE 1 : LES NUMEROS DES SOMMETS :
      LISTE(1) = -100
      NBLIST   = 1
      NINOPS   = 1
      CALL NIVLIB(M,'NOPO',NINOPS,1)
      CALL ELIMNO(M,NFNOPO,NINOPO,NBLIST,LISTE,NFNOPO,NINOPS,IAD)
      NOPT     = 1
      CALL TUERSD(M,'NOPO',NINOPO,NOPT)
      NINOPO   = NINOPS
      CALL TUER('COOR',M)
C     --- ETAPE 2 : FAIRE TOURNER LES REFERENCES : (D'APRES M(IAD))
C     POINT :  NTNRS(*), ARETE :  ARET(*) ET FACE NTFR(6,*).
      DO 5 I=1,NP
         K                    = M( IAD + I - 1 )
         M( IAREFS + K - 1 )  = NTNRS(I)
    5 CONTINUE
C
      DO 6 I=1,NA
         NPINT = ARETG(I,4)
         DO 7 J=1,2
            IOLD = ARETG(I,J)
            INEW = M( IAD + IOLD - 1 )
            ARETG(I,J) = INEW
    7    CONTINUE
         IEX1 = ARETG(I,1)
         IEX2 = ARETG(I,2)
         IF ( IEX2 .LT. IEX1 ) THEN
            IEXI = IEX2
            IEX2 = IEX1
            IEX1 = IEXI
            ARETG(I,1) = IEX1
            ARETG(I,2) = IEX2
            DO 71 J=1,NPINT
               NUMINT(J) = ARETG(I,J+5)
   71       CONTINUE
            DO 72 J=1,NPINT
               ARETG(I,J+5) = NUMINT(NPINT - J + 1 )
   72       CONTINUE
         END IF
         CODA2(I) =  ( NP + 1 ) * IEX1 + IEX2
         CODA1(I) = I
    6 CONTINUE
      CALL TRIEN2(CODA2,CODA1,NA)
C
      DO 8 I = 1,NE
         NCGE  = TABELG(I,1)
         NBSOM = NBSOME(NCGE)
         DO 8 J = 1,NBSOM
           IOLD = TABELG(I,J+3)
           INEW = M( IAD + IOLD - 1 )
           TABELG(I,J+3) = INEW
    8 CONTINUE
C
      CALL READRE(2,'SOOR',IAXYZ,3*NP,M,IRET)
      DO 9 I = 1,NP
         DO 9 K=1,3
            XM( IAXYZ + 3*(I-1) + K - 1 )  = XYZG(K,I)
    9 CONTINUE
      DO 10 I = 1,NP
         INEW = M ( IAD + I - 1 )
         DO 10 K=1,3
            XYZG(K,INEW) = XM( IAXYZ + 3*(I-1) + K - 1 )
   10 CONTINUE
      CALL TUER('SOOR',M)
C
      IF ( NBFR .NE. 0 ) THEN
         DO 11 I=1,NBFR
            IREF  = NTFR(1,I)
            NCGEF = NTFR(2,I)
            M( IADESC + 6*(I-1)     ) = IREF
            M( IADESC + 6*(I-1) + 1 ) = NCGEF
            DO 11 J=3,2+NCGEF
               IOLD = NTFR(J,I)
               INEW = M( IAD + IOLD - 1 )
               M( IADESC + 6*(I-1) + J - 1 ) = INEW
   11   CONTINUE
      END IF
C     ---------------------------------------------------------------
C     ------   CONSTRUIRE UN GEOM GROSSIER ( REFERENCE A 0 )   ------
C     ---------------------------------------------------------------
      NCCF = 0
      NFGEOM = 0
CCCC      NIGEOM = 0
      CALL NIVLIB(M,'GEOM',NIGEOM,1)
      IMPRS = IMPRE
      IMPRE = 0
      CALL BAVARD(IMPRE)
      CALL NOPGEO(M,NFNOPO,NINOPO,NFGEOM,NIGEOM,NCCF)
      NOPT = 1
      CALL TUERSD(M,'NOPO',NINOPO,NOPT)
      IMPRE = IMPRS
      CALL BAVARD(IMPRE)
C     ---------------------------------------------------------------
C     ------   CONSTRUIRE UN GEOM COMPLET ET LE TABLEAU DES FACES ---
C     ------   LA S.D. GEOM CONTIENT LE MAILLAGE GROSSIER      ------
C     ---------------------------------------------------------------
      CALL COLFA1(M,NFGEOM,NIGEOM,ARETG,CODA1,CODA2,NA,M(IAREFS),
     +            NP,M(IADESC),NBFR,NUMERO,IADRE,CODEF,NF,TABFAG,FAVO,
     +            ARFA,IMPRE)
      CALL TUER('DESC',M)
      END
