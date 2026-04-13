      SUBROUTINE INFOGE(M,IOPT,TYPESD,NIVEAU,TAB2,TAB3,TAB4,TAB5,TAB6,
     +                  TAB7,NUMREC,XREC,YREC,ZREC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER DES INFORMATIONS SUR UNE S.D. DE MAILLAGE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1986
C  ...................................................................
      CHARACTER*4 TYPESD,TEXTE(6)*25
      DIMENSION M(*)
      INTEGER TAB2(*),TAB3(*),TAB4(*),TAB5(*),NOPO(20),NONO(20),NTOT(9),
     +        TAB7(*)
      REAL TAB6(*)
      DATA NTOT/1,3,6,8,14,20,26,-100,5/
 1011 FORMAT(A25,I6,' : ',G15.7,2X,G15.7)
 2011 FORMAT(A25,I6,' : ',G15.7,2X,G15.7,2X,G15.7)
 1006 FORMAT(A25,I6,' : ',5(I6,1X))
 1000 FORMAT(A25)
 2000 FORMAT(A25,I6)
      TEXTE(3) = '  **  PAS D''ITEM RETROUVE'
      TEXTE(4) = '  **  NO SUCH ITEM       '
      TEXTE(5) = '  %%  WARNING INFOGE, CODE'
      TEXTE(6) = '  %%  WARNING INFOGE, CODE '
C
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      IF ( TYPESD .NE. 'GEOM' ) THEN
         ICODE = -1
         WRITE (IMPRIM,2000) TEXTE(5+ILANG),ICODE
         STOP
      END IF
C
      IF ( IOPT .EQ. 0 ) THEN
C        -CAS0-------------------
C        ------   RETOUR   ------
C        ------------------------
         RETURN
      ELSE IF ( IOPT .EQ. - 1 ) THEN
C        -CAS-1------------------
C        ------   IMAGE    ------
C        ------------------------
          NFSD = 0
         CALL IMGEOM(M,NFSD,NIVEAU,NUMREC)
      ELSE IF ( IOPT .EQ. 1 ) THEN
C        -CAS1---------------------------------
C        ------   TABLEAU GEO2           ------
C        --------------------------------------
         CALL IMGEO2(TAB2,TAB3,NV,TAB4,NF,TAB5,NA,TAB6,TAB6,NDIM,NS,3)
      ELSE IF ( IOPT .EQ. 6 ) THEN
C        -CAS6------------------------------------------
C        ------   POINT DE REFERENCE DONNEE   ----------
C        -----------------------------------------------
         NP = TAB2(2)
         NBITEM = 0
         NBEL   = 0
         TEXTE(1) = ' POINTS DE REFERENCE     '
         TEXTE(2) = ' POINTS WITH REFERENCE   '
         DO 6 J=1,NP
            NREF = TAB7(J)
            IF ( NUMREC .EQ. NREF ) GO TO 61
            GO TO 6
   61       CONTINUE
            NBITEM = 1
            NBEL = NBEL + 1
            IF ( NBEL .LT. 20 ) THEN
               NOPO(NBEL) = J
            ELSE
               NOPO(NBEL) = J
               CALL KONKAT(NOPO,NBEL)
               IF ( NBEL .EQ. 20 ) THEN
                  ILANG1=ILANG+1
                  WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                                (NOPO(KK),KK=1,NBEL)
                  NBEL = 0
              END IF
            END IF
    6    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(3+ILANG)
         END IF
         IF ( NBEL .NE. 0 ) THEN
            CALL KONKAT(NOPO,NBEL)
            ILANG1=ILANG+1
            WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                          (NOPO(KK),KK=1,NBEL)
         END IF
      ELSE IF ( IOPT .EQ. 10 ) THEN
C        -CAS10-----------------------------------------
C        ------   ELEMENT DE SOUS-DOMAINE DONNE   ------
C        -----------------------------------------------
         NBVOL = TAB2(5)
         I = 1
         NBITEM = 0
         NBEL   = 0
         TEXTE(1) = ' ELEMENTS DE SOUS DOMAINE'
         TEXTE(2) = ' ELEMENTS WITH SUB-DOMAIN'
         DO 100 J=1,NBVOL
            NBFE = TAB3(I)
            I = I + NBFE + 1
            NDSDE = TAB3(I)
            I = I + 1
            IF ( NUMREC .EQ. NDSDE ) GO TO 101
            GO TO 100
  101       CONTINUE
            NBITEM = 1
            NBEL = NBEL + 1
            IF ( NBEL .LT. 20 ) THEN
               NOPO(NBEL) = J
            ELSE
               NOPO(NBEL) = J
               CALL KONKAT(NOPO,NBEL)
               IF ( NBEL .EQ. 20 ) THEN
                  ILANG1=ILANG+1
                  WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                          (NOPO(KK),KK=1,NBEL)
                  NBEL = 0
               END IF
            END IF
  100    CONTINUE
         IF ( NBITEM .EQ. 0 ) THEN
            WRITE (IMPRIM,1000) TEXTE(3+ILANG)
         END IF
         IF ( NBEL .NE. 0 ) THEN
            CALL KONKAT(NOPO,NBEL)
            ILANG1=ILANG+1
            WRITE (IMPRIM,1006) TEXTE(ILANG1),NUMREC,
     +                          (NOPO(KK),KK=1,NBEL)
         END IF
      ELSE IF ( IOPT .EQ. 11 ) THEN
C        -CAS11----------------------------------
C        ------   COORDONNEES D'UN POINT   ------
C        ----------------------------------------
         NDIM = TAB2(1)
         NP   = TAB2(2)
         IF ( NUMREC .GT. NP .OR. NUMREC .LE. 0 ) THEN
            WRITE (IMPRIM,2000) TEXTE(5+ILANG),IOPT
            RETURN
         END IF
         XX = TAB6( NDIM * ( NUMREC - 1 ) + 1 )
         YY = TAB6( NDIM * ( NUMREC - 1 ) + 2 )
         ZZ = TAB6( NDIM * ( NUMREC - 1 ) + 3 )
         TEXTE(1) = ' COORDONNEES DU POINT    '
         TEXTE(2) = ' LOCATION OF POINT       '
         WRITE (IMPRIM,2011) TEXTE(ILANG+1),NUMREC,XX,YY,ZZ
      ELSE
C        -CAS.AUTRE--------------
C        ------   RETOUR   ------
C        ------------------------
         TEXTE(1) = ' UTILISER INFOXX         '
         TEXTE(2) = ' RUN INFOXX              '
         WRITE (IMPRIM,1000) TEXTE(ILANG+1)
         RETURN
      END IF
      END
