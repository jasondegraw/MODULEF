      SUBROUTINE ELNOFA (NO,K,NBNOFK,NONOFK)
C /UPDATE ADD NAME=ELNOFA,SSI=82121621
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. ELNOFA
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FOURNIR LE NUMERO DE TOUS LES NOEUDS DE L ELEMENT DE CODE NO
C ----- DE LA FACE K SI L ELEMENT EST TRIDIMENSIONNEL
C
C ATTENTION : NE PAS CONFONDRE AVEC LES RESULTATS DU SP ELTYCA
C ----------- ICI LE NO DE TOUS LES NOEUDS DE LA FACE EST FOURNI
C             DANS ELTYCA SEULS LES NOEUDS INTERNES SONT FOURNIS
C
C PARAMETRES D ENTREE :
C ---------------------
C NO     : NUMERO DE CODE DE L ELEMENT (CF SOUS PROGRAMME DE DEFINITION)
C          L INTERPOLATION A ETE PRISE EN COMPTE
C K      : NO DE LA FACE DONT LE NO DES NOEUDS EST DEMANDE
C
C PARAMETRES RESULTATS :
C ----------------------
C NBNOFK : NOMBRE DE NOEUDS DE LA FACE K
C NONOFK : NO DES NOEUDS DE LA FACE K
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET  LAN189 PARIS ET INRIA  SEPTEMBRE 1981
C ......................................................................
C
C
C
C
      INTEGER NONOFK(*)
      INTEGER NOTEP2(6,4),NOPER2(8,5),NOHEQ2(8,6)
      DATA     NOTEP2 / 1,3,2,7,6,5,   1,4,3,8,10,7,   1,2,4,5,9,8,
     +                  2,3,4,6,10,9/
      DATA     NOPER2 / 1,3,2,9,8,7,0,0,      1,4,6,3,10,15,12,9,
     +                  1,2,5,4,7,11,13,10,   4,5,6,13,14,15,0,0,
     +                  2,3,6,5,8,12,14,11/
      DATA     NOHEQ2 / 1,4,3,2,12,11,10, 9,  1,5,8,4,13,20,16,12,
     +                  1,2,6,5, 9,14,17,13,  5,6,7,8,17,18,19,20,
     +                  2,3,7,6,10,15,18,14,  4,8,7,3,16,19,15,11/
C
      IF(NO .EQ.13) THEN
C
C     ==================================================================
C     TETR 3P2C
C     ==================================================================
C
C     TYPE FACE TRIANGULAIRE P2
C     -------------------------
C
  200 NBNOFK = 6
  202      DO 205 I=1,NBNOFK
           NONOFK(I) = NOTEP2(I,K)
  205      CONTINUE
      RETURN
      END IF
C
      IF(NO.EQ.21.OR.NO.EQ.23) THEN
      IF(NO.EQ.23) GO TO 220
C
C     ==================================================================
C     PENT 3R1C
C     ==================================================================
C
  210 GOTO ( 211 , 212 , 212 , 211 , 212 ) , K
C
C     TYPE FACE TRIANGULAIRE P1
C     -------------------------
C
  211 NBNOFK = 3
      GOTO 224
C
C     TYPE FACE QUADRANGULAIRE Q1
C     ---------------------------
C
  212 NBNOFK = 4
      GOTO 224
C
C     ==================================================================
C     PENT 3R2C
C     ==================================================================
C
  220 GOTO ( 221 , 222 , 222 , 221 , 222 ) , K
C
C     TYPE FACE TRIANGULAIRE P2
C     -------------------------
C
  221 NBNOFK = 6
      GOTO 224
C
C     TYPE FACE QUADRANGULAIRE Q2 SANS BARYCENTRE
C     -------------------------------------------
C
  222 NBNOFK = 8
  224      DO 225 I=1,NBNOFK
           NONOFK(I) = NOPER2(I,K)
  225      CONTINUE
      RETURN
      END IF
C
      IF(NO.EQ.16.OR.NO.EQ.18) THEN
      IF(NO.EQ.18) GO TO 240
C
C     ==================================================================
C     HEXA 3Q1C
C     ==================================================================
C
  230 NBNOFK = 4
      GOTO 242
C
C     ==================================================================
C     HEXA 3Q2C
C     ==================================================================
C
C     TYPE FACE QUADRANGULAIRE Q2 SANS BARYCENTRE
C     -------------------------------------------
C
  240 NBNOFK = 8
  242      DO 245 I=1,NBNOFK
           NONOFK(I) = NOHEQ2(I,K)
  245      CONTINUE
      RETURN
      END IF
      END
