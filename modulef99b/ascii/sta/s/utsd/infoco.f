      SUBROUTINE INFOCO(M,IOPT,TYPESD,NIVEAU,TAB2,TAB3,TAB4,NUMREC,
     +                  XREC,YREC,ZREC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER DES INFORMATIONS SUR UNE S.D. COOR
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1987
C  ...................................................................
      CHARACTER*4 TYPESD,TEXTE(6)*25
      DIMENSION M(*)
      INTEGER TAB2(*),TAB3(*),NOPO(20),NONO(20),NTOT(9)
      REAL TAB4(*)
      DATA NTOT/1,3,6,8,14,20,26,-100,5/
 1011 FORMAT(A25,I6,' : ',G15.7,2X,G15.7)
 2011 FORMAT(A25,I6,' : ',G15.7,2X,G15.7,2X,G15.7)
 1006 FORMAT(A25,I6,' : ',5(I6,1X))
 1000 FORMAT(A25)
 2000 FORMAT(A25,I6)
      TEXTE(3) = '  **  PAS D''ITEM RETROUVE'
      TEXTE(4) = '  **  NO SUCH ITEM       '
      TEXTE(5) = '  %%  ERREUR INFOCO, CODE'
      TEXTE(6) = '  %%  ERROR INFOCO, CODE '
C
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      IF ( TYPESD .NE. 'COOR' ) THEN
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
          CALL IMCOOR(M,NFSD,NIVEAU,NUMREC)
      ELSE IF ( IOPT .EQ. 1 ) THEN
C        -CAS1---------------------------------
C        ------   TABLEAU COO2           ------
C        --------------------------------------
         CALL IMCOO2(TAB2)
      ELSE IF ( IOPT .EQ. 11 ) THEN
C        -CAS11----------------------------------
C        ------   COORDONNEES D'UN POINT   ------
C        ----------------------------------------
          NDIM = TAB2(3)
          NP   = TAB2(4)
          IF ( NUMREC .GT. NP .OR. NUMREC .LE. 0  ) THEN
             WRITE (IMPRIM,2000) TEXTE(5+ILANG),IOPT
             RETURN
          END IF
          XX   = TAB4( NDIM * ( NUMREC - 1 ) + 1 )
          YY   = TAB4( NDIM * ( NUMREC - 1 ) + 2 )
          TEXTE(1) = ' COORDONNEES DU POINT    '
          TEXTE(2) = ' LOCATION OF POINT       '
          IF ( NDIM .EQ. 3 ) THEN
             ZZ   = TAB4( NDIM * ( NUMREC - 1 ) + 3 )
             WRITE (IMPRIM,2011) TEXTE(ILANG+1),NUMREC,XX,YY,ZZ
          ELSE
             WRITE (IMPRIM,1011) TEXTE(ILANG+1),NUMREC,XX,YY
          END IF
      ELSE
C        -CAS.AUTRE--------------
C        ------   RETOUR   ------
C        ------------------------
         RETURN
      END IF
      END
