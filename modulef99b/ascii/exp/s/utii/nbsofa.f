      FUNCTION NBSOFA ( NCOGEL , K )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     FONCTION  NBSOFA
C                    ------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RETOURNER LE NOMBRE DE SOMMETS DE LA FACE K
C ----- D UN ELEMENT DE CODE GEOMETRIQUE NCOGEL
C
C NCOGEL : 1 NOEUD
C          2 SEGMENT
C          3 TRIANGLE
C          4 QUADRANGLE
C          5 TETRAEDRE
C          6 PENTAEDRE
C          7 HEXAEDRE
C          8,... ERREUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : ALAIN PERRONNET LAN189 PARIS ET INRIA OCTOBRE 1981
C ......................................................................
      INTEGER  NPENTA(5)
      COMMON / UNITES / LECTEU,IMPRIM,NUNITE(30)
      DATA     NPENTA / 3 , 4 , 4 , 3 , 4 /
11000 FORMAT('0ERREUR NBSOFA:CODE ELEMENT NCOGEL=',I12,'<=0 OU >7'/)
C
      IF( NCOGEL .LE. 0 .OR. NCOGEL .GT. 7 ) GOTO 1000
      GOTO ( 1000 , 1000 , 1000 , 1000 , 50 , 60 , 70 , 1000 ) , NCOGEL
C
C     TETRAEDRE
C     =========
C
   50 NBSOFA = 3
      GOTO 2000
C
C     PENTAEDRE
C     =========
C
   60 NBSOFA = NPENTA( K )
      GOTO 2000
C
C     HEXAEDRE
C     ========
C
   70 NBSOFA = 4
      GOTO 2000
C
 1000 WRITE(IMPRIM,11000) NCOGEL
      CALL ARRET( 100 )
C
 2000 RETURN
      END
