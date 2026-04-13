      SUBROUTINE INFOBB(M,IOPT,TYPESD,NIVEAU,TAB2,TAB3,TAB4,DTAB4,
     +                  NUMREC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER DES INFORMATIONS SUR UNE S.D. B
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1987
C  ...................................................................
      CHARACTER*4 TYPESD,TEXTE(6)*25
      DIMENSION M(*)
      INTEGER TAB2(*),TAB3(*),NOPO(20),NONO(20)
      REAL TAB4(*)
      DOUBLE PRECISION DTAB4(*)
 1011 FORMAT(A25,I6,' : ',G15.7,2X,G15.7)
 2011 FORMAT(A25,I6,' : ',G15.7,2X,G15.7,2X,G15.7)
 1006 FORMAT(A25,I6,' : ',5(I6,1X))
 1000 FORMAT(A25)
 2000 FORMAT(A25,I6)
      TEXTE(3) = '  **  PAS D''ITEM RETROUVE'
      TEXTE(4) = '  **  NO SUCH ITEM       '
      TEXTE(5) = '  %%  ERREUR INFOB , CODE'
      TEXTE(6) = '  %%  ERROR INFOB  , CODE '
C
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      IF ( TYPESD .NE. 'B   ' ) THEN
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
          ND = TAB2(9)
          IF ( ND .NE. 0 ) THEN
             CALL IMB(M,NFSD,NIVEAU,NUMREC)
          ELSE
          END IF
      ELSE IF ( IOPT .EQ. 1 ) THEN
C        -CAS1---------------------------------
C        ------   TABLEAU B2             ------
C        --------------------------------------
         IMPR1 = 2
         CALL IMB23(TAB2,TAB3,IMPR1)
      ELSE IF ( IOPT .EQ. 2 ) THEN
C        -CAS2-----------------------------------
C        ------   EXTREMA                  ------
C        ----------------------------------------
         MAXI = 1
         NFB  = 0
         CALL MAXDLB(M,M,M,NFB,NIVEAU,MAXI,NUMREC)
      ELSE IF ( IOPT .EQ. 3 ) THEN
C        -CAS3-----------------------------------
C        ------   EXTREMA                  ------
C        ----------------------------------------
         MAXI = -1
         NFB  = 0
         CALL MAXDLB(M,M,M,NFB,NIVEAU,MAXI,NUMREC)
      ELSE IF ( IOPT .EQ. 4 ) THEN
C        -CAS4-----------------------------------
C        ------   EXTREMA                  ------
C        ----------------------------------------
         MAXI = 0
         NFB  = 0
         CALL MAXDLB(M,M,M,NFB,NIVEAU,MAXI,NUMREC)
      ELSE IF ( IOPT .EQ. 5 ) THEN
C        -CAS5------------------------------------
C        ------   SOLUTION PARTICULIERE     ------
C        -----------------------------------------
         WRITE (IMPRIM,2000) TEXTE(ILANG+5),IOPT
      ELSE
C        -CAS.AUTRE--------------
C        ------   RETOUR   ------
C        ------------------------
         RETURN
      END IF
      END
