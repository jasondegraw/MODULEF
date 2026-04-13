      SUBROUTINE INFOTA(M,IOPT,TYPESD,NIVEAU,TAB2,TAB3,TAB4,TAB5,
     +                  NUMREC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER DES INFORMATIONS SUR UNE S.D. COOR
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1987
C  ...................................................................
      CHARACTER*4 TYPESD,TEXTE(6)*25
      DIMENSION M(*)
      INTEGER TAB2(*),TAB3(*),TAB4(*),TAB5(*),NOPO(20),NONO(20)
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
      IF ( TYPESD .NE. 'TAE ' ) THEN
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
          CALL IMTAE(M,NFSD,NIVEAU,NUMREC)
      ELSE
C        -CAS.AUTRE--------------
C        ------   RETOUR   ------
C        ------------------------
         RETURN
      END IF
      END
