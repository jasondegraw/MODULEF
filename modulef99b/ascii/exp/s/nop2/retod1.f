C/MEMBR ADD NAME=RETOD1
      SUBROUTINE RETOD1(COOR,ELEM,NEL1,NEL2,NE,NP,LRET )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EFFECTUER UN RETOURNEMENT D'ARETE ENTRE LE TRIANGLE NEL1 ET LE
C ---   QUADRANGLE NEL2.
C
C IN :
C --
C COOR : TABLEAU DES COORDONNEES DES SOMMETS DU MAILLAGE.
C NEL1 : NUMERO DU TRIANGLE.
C NEL2 : NUMERO DU QUADRANGLE.
C NE   : NOMBRE D'ELEMENTS DU MAILLAGE.
C NP   : NOMBRE DE SOMMETS DU MAILLAGE.
C
C IN/OUT :
C ------
C ELEM : TABLEAU DESCRIPTIF DES ELEMENTS DU MAILLAGE (CF. "RETODI").
C
C OUT :
C ---
C LRET : SI LRET=0, LE SWAP EST EFFECTUE, IL NE L'EST PAS SI LRET=-1.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : JF. BOUGEL  - 1993
C ......................................................................
      INTEGER NEL1,NEL2,NE,NP
      REAL COOR(2,NP)
      INTEGER ELEM(14,NE)
      INTEGER G1(4),G2(4),NOPT(2),INDI(2),INDJ(2),H1(4),H2(4)
      INTEGER NREFP1(4),NREFP2(4),NREFA1(4),NREFA2(4)
      INTEGER MOD3(3),MOD4(4)
      DATA MOD3/2,3,1/
      DATA MOD4/2,3,4,1/

      LRET = -1
C
C     ON RECHERCHE LES 2 COUPLES D'INDICES (I,J) POUR LESQUELS
C     ELEM(I+1,NEL1) = ELEM(J+1,NEL2) :
C
      NCONT = 0
      DO 1 I = 1,3
         DO 2 J = 1,4
            IF (ELEM(I+1,NEL1) .EQ. ELEM(J+1,NEL2)) THEN
               NCONT = NCONT + 1
               NOPT(NCONT) = ELEM(I+1,NEL1)
               INDI(NCONT) = I
               INDJ(NCONT) = J
            ENDIF
 2       CONTINUE
 1    CONTINUE

      IF (ELEM(MOD3(INDI(1))+1,NEL1) .EQ. 
     +    ELEM(INDI(2)+1,NEL1)) THEN
         NOI = INDI(1)
         NOJ = INDJ(2)
      ELSE
         NOI = INDI(2)
         NOJ = INDJ(1)
      ENDIF
C
C     ON RECUPERE LA NUMEROTATION GLOBALE DES SOMMETS DU TRIANGLES,
C     AINSI QUE LES REFERENCES DES SOMMETS ET ARETES.
C
      G1(1) = ELEM(NOI+1,NEL1)
      G1(2) = ELEM(MOD3(NOI)+1,NEL1)
      G1(3) = ELEM(MOD3(MOD3(NOI))+1,NEL1)

      NREFP1(1) = ELEM(NOI+9,NEL1)
      NREFP1(2) = ELEM(MOD3(NOI)+9,NEL1)
      NREFP1(3) = ELEM(MOD3(MOD3(NOI))+9,NEL1)

      NREFA1(1) = ELEM(NOI+5,NEL1)
      NREFA1(2) = ELEM(MOD3(NOI)+5,NEL1)
      NREFA1(3) = ELEM(MOD3(MOD3(NOI))+5,NEL1)
C
C     PUIS CELLE DES SOMMETS DU QUADRANGLE :
C
      G2(1) = ELEM(NOJ+1,NEL2)
      NREFP2(1) = ELEM(NOJ+9,NEL2)
      NREFA2(1) = ELEM(NOJ+5,NEL2)
      JAUX = MOD4(NOJ)
      G2(2) = ELEM(JAUX+1,NEL2)
      NREFP2(2) = ELEM(JAUX+9,NEL2)
      NREFA2(2) = ELEM(JAUX+5,NEL2)
      JAUX = MOD4(JAUX)
      G2(3) = ELEM(JAUX+1,NEL2)
      NREFP2(3) = ELEM(JAUX+9,NEL2)
      NREFA2(3) = ELEM(JAUX+5,NEL2)
      JAUX = MOD4(JAUX)
      G2(4) = ELEM(JAUX+1,NEL2)
      NREFP2(4) = ELEM(JAUX+9,NEL2)
      NREFA2(4) = ELEM(JAUX+5,NEL2)
C
C     ON MESURE LA QUALITE DU TRIANGLE ET DU QUADRANGLE :
C
      CALL MESELE(COOR,G1,1,QUAL01,SURFA,IRET01)
      CALL MESELQ(COOR,G2,1,QUAL02,SURFA,IRET02)
      QUAL00 = QUAL01 + QUAL02
      ICHOIX = 0
C
C     ON SIMULE LES 4 POSSIBILITES DE SWAP :
C
C     PREMIERE POSSIBILITE :
C
      H1(1) = G2(2)
      H1(2) = G2(3)
      H1(3) = G1(3)
      CALL MESELE(COOR,H1,1,QUAL11,SURFA,IRET11)

      H2(1) = G1(3) 
      H2(2) = G2(3)
      H2(3) = G2(4)
      H2(4) = G2(1)
      CALL MESELQ(COOR,H2,1,QUAL12,SURFA,IRET12)

      IF (IRET11 .EQ. 0 .AND. IRET12 .EQ. 0 .AND.
     +    (QUAL11 + QUAL12) .GT. QUAL00) THEN
         ICHOIX = 1
         QUAL00 = QUAL11 + QUAL12
      ENDIF
C
C     DEUXIEME POSSIBILITE :
C
      H1(1) = G2(4)
      H1(2) = G2(1)
      H1(3) = G1(3)
      CALL MESELE(COOR,H1,1,QUAL21,SURFA,IRET21)

      H2(1) = G2(2) 
      H2(2) = G2(3)
      H2(3) = G2(4)
      H2(4) = G1(3)
      CALL MESELQ(COOR,H2,1,QUAL22,SURFA,IRET22)

      IF (IRET21 .EQ. 0 .AND. IRET22 .EQ. 0 .AND.
     +    (QUAL21 + QUAL22) .GT. QUAL00) THEN
         ICHOIX = 2
         QUAL00 = QUAL21 + QUAL22
      ENDIF
C
C     TROISIEME POSSIBILITE :
C
      H1(1) = G2(2)
      H1(2) = G2(3)
      H1(3) = G2(4)
      CALL MESELE(COOR,H1,1,QUAL31,SURFA,IRET31)

      H2(1) = G1(2) 
      H2(2) = G1(3)
      H2(3) = G1(1)
      H2(4) = G2(4)
      CALL MESELQ(COOR,H2,1,QUAL32,SURFA,IRET32)

      IF (IRET31 .EQ. 0 .AND. IRET32 .EQ. 0 .AND.
     +    (QUAL31 + QUAL32) .GT. QUAL00) THEN
         ICHOIX = 3
         QUAL00 = QUAL31 + QUAL32
      ENDIF
C
C     QUATRIEME POSSIBILITE :
C
      H1(1) = G2(3)
      H1(2) = G2(4)
      H1(3) = G2(1)
      CALL MESELE(COOR,H1,1,QUAL41,SURFA,IRET41)

      H2(1) = G1(2) 
      H2(2) = G1(3)
      H2(3) = G1(1)
      H2(4) = G2(3)
      CALL MESELQ(COOR,H2,1,QUAL42,SURFA,IRET42)

      IF (IRET41 .EQ. 0 .AND. IRET42 .EQ. 0 .AND.
     +    (QUAL41 + QUAL42) .GT. QUAL00) THEN
         ICHOIX = 4
         QUAL00 = QUAL41 + QUAL42
      ENDIF
C
C     ON REALISE LE SWAP :
C
      IF (ICHOIX .EQ. 0) RETURN

      IF (ICHOIX .EQ. 1) THEN
         ELEM(2,NEL1) = G2(2)
         ELEM(3,NEL1) = G2(3)
         ELEM(4,NEL1) = G1(3)
         ELEM(6,NEL1) = NREFA2(2)
         ELEM(7,NEL1) = 0
         ELEM(8,NEL1) = NREFA1(3)
         ELEM(10,NEL1) = NREFP2(2)
         ELEM(11,NEL1) = NREFP2(3)
         ELEM(12,NEL1) = NREFP1(3)
         
         ELEM(2,NEL2) = G1(3)
         ELEM(3,NEL2) = G2(3)
         ELEM(4,NEL2) = G2(4)
         ELEM(5,NEL2) = G2(1)
         ELEM(6,NEL2) = 0
         ELEM(7,NEL2) = NREFA2(3)
         ELEM(8,NEL2) = NREFA2(4)
         ELEM(9,NEL2) = NREFA1(2)
         ELEM(10,NEL2) = NREFP1(3)
         ELEM(11,NEL2) = NREFP2(3)
         ELEM(12,NEL2) = NREFP2(4)
         ELEM(13,NEL2) = NREFP2(1)

         LRET = 0
         RETURN
      ENDIF

      IF (ICHOIX .EQ. 2) THEN
         ELEM(2,NEL1) = G2(4)
         ELEM(3,NEL1) = G2(1)
         ELEM(4,NEL1) = G1(3)
         ELEM(6,NEL1) = NREFA2(4)
         ELEM(7,NEL1) = NREFA1(2)
         ELEM(8,NEL1) = 0
         ELEM(10,NEL1) = NREFP2(4)
         ELEM(11,NEL1) = NREFP2(1)
         ELEM(12,NEL1) = NREFP1(3)
         
         ELEM(2,NEL2) = G2(2)
         ELEM(3,NEL2) = G2(3)
         ELEM(4,NEL2) = G2(4)
         ELEM(5,NEL2) = G1(3)
         ELEM(6,NEL2) = NREFA2(2)
         ELEM(7,NEL2) = NREFA2(3)
         ELEM(8,NEL2) = 0
         ELEM(9,NEL2) = NREFA1(3)
         ELEM(10,NEL2) = NREFP2(2)
         ELEM(11,NEL2) = NREFP2(3)
         ELEM(12,NEL2) = NREFP2(4)
         ELEM(13,NEL2) = NREFP1(3)

         LRET = 0
         RETURN
      ENDIF

      IF (ICHOIX .EQ. 3) THEN
         ELEM(2,NEL1) = G2(2)
         ELEM(3,NEL1) = G2(3)
         ELEM(4,NEL1) = G2(4)
         ELEM(6,NEL1) = NREFA2(2)
         ELEM(7,NEL1) = NREFA2(3)
         ELEM(8,NEL1) = 0
         ELEM(10,NEL1) = NREFP2(2)
         ELEM(11,NEL1) = NREFP2(3)
         ELEM(12,NEL1) = NREFP2(4)
         
         ELEM(2,NEL2) = G1(2)
         ELEM(3,NEL2) = G1(3)
         ELEM(4,NEL2) = G1(1)
         ELEM(5,NEL2) = G2(4)
         ELEM(6,NEL2) = NREFA1(2)
         ELEM(7,NEL2) = NREFA1(3)
         ELEM(8,NEL2) = 0
         ELEM(9,NEL2) = NREFA2(4)
         ELEM(10,NEL2) = NREFP1(2)
         ELEM(11,NEL2) = NREFP1(3)
         ELEM(12,NEL2) = NREFP1(1)
         ELEM(13,NEL2) = NREFP2(4)

         LRET = 0
         RETURN
      ENDIF

      IF (ICHOIX .EQ. 4) THEN
         ELEM(2,NEL1) = G2(3)
         ELEM(3,NEL1) = G2(4)
         ELEM(4,NEL1) = G2(1)
         ELEM(6,NEL1) = NREFA2(3)
         ELEM(7,NEL1) = NREFA2(4)
         ELEM(8,NEL1) = 0
         ELEM(10,NEL1) = NREFP2(3)
         ELEM(11,NEL1) = NREFP2(4)
         ELEM(12,NEL1) = NREFP2(1)

         ELEM(2,NEL2) = G1(2)
         ELEM(3,NEL2) = G1(3)
         ELEM(4,NEL2) = G1(1)
         ELEM(5,NEL2) = G2(3)
         ELEM(6,NEL2) = NREFA1(2)
         ELEM(7,NEL2) = NREFA1(3)
         ELEM(8,NEL2) = NREFA2(2)
         ELEM(9,NEL2) = 0
         ELEM(10,NEL2) = NREFP1(2)
         ELEM(11,NEL2) = NREFP1(3)
         ELEM(12,NEL2) = NREFP1(1)
         ELEM(13,NEL2) = NREFP2(3)

         LRET = 0
         RETURN
      ENDIF
      
      END

