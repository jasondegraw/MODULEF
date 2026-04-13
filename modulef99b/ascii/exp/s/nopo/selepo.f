      SUBROUTINE SELEPO(NPO,NUMPOI,LSAT,NSAT,NBRE,NPOS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : VOIR SI L' ELEMENT CONSIDERE CONTIENT UN POINT 'A' AFFINER
C  ---
C  IN :
C  --
C  NPO    : NOMBRE DE POINTS DE L' ELEMENT
C  NUMPOI : NUMERO DE CES POINTS
C  LSAT   : NOMBRE DE POINTS DE LA LISTE GLOBALE
C  NSAT   : NUMERO DE CES POINTS
C  OUT :
C  ---
C  NBRE   : 0 PAS DE POINTS COMMUNS
C           NOMBRE DE POINTS RENCONTRES ( 1 A 4 )
C  NPOS   : POSITION ET MULTIPLICITE DES POINTS RENCONTRES
C  ...................................................................
      INTEGER NUMPOI(*),NSAT(*),NPOS(*)
C
      NBRE  = 0
      DO 2 J=1,NPO
         NPOS(J) = 0
         NUMELE  = NUMPOI(J)
         DO 1 K=1,LSAT
            NUMAFF = NSAT(K)
            IF ( NUMELE .NE. NUMAFF ) GO TO 1
C          LE POINT EST TROUVE  -----
            NPOS(J) = NPOS(J) + 1
    1    CONTINUE
         IF ( NPOS(J) .NE. 0 )  NBRE = NBRE + 1
    2 CONTINUE
      END
