      SUBROUTINE APFRO(NP,NE,NOP5,NCOPNP,IFRO,NP1,NEVE,LDEP)
C  *************************************************************
C           SUBROUTINE APFRO
C           ----------------
C  *************************************************************
C
C  BUT  : CONSTRUIR LE TABLEAU IFRO(I), I=1,NP+1, AINSI DEFINI:
C  ---    IFRO(1)= NOMBRE MAXIMUM DE 'VOISINS' DES SOMMETS.
C         IFRO(I)= NUMERO DE REFERENCE DU SOMMET I-1 (I=2,NP+1).
C         LE TABLEAU IFRO FAIT PARTIE DES TABLEAUX ASSOCIES A LA
C         S.D.S. NOPO SI NCOPNP=1>
C
C  PARAMETRES D ENTREE
C  -------------------
C  NP     : NOMRE DE POINTS
C  NE     : NOMBRE D ELEMENTS
C  NOP5   : TABLEAU NOP5 DE LA SDE NOPO
C  NCOPNP : =1 => COINCIDENCE DE NOEUDS ET POINTS
C           =0    SINON
C  NEVE   : CF. S.P. TAV1
C
C  EN SORTIE
C  ---------
C  IFRO(I), I=1,NP+1
C  NP1    : NOMBRE DE SOMMETS INTERNES
C  LDEP   : LONGUEUR DU TABLEAU NDEP (CF. S.P. COMPAT)
C
C  *************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  *************************************************************
      DIMENSION IFRO(*),NOP5(*),NONO(3),NEVE(*)
      DO 1 I=1,NP+1
    1 IFRO(I)=0
      IA=0
      IF(NCOPNP.NE.1) GO TO 10
      DO 8 I=1,NE
      NMAE=NOP5(IA+2)
      NNO=NOP5(IA+4)
      IF(NMAE.NE.0) GO TO 2
      IA=IA+4+NNO
      GO TO 8
    2 IA=IA+4
      DO 3 J=1,3
    3 NONO(J)=NOP5(IA+J)
      IA=IA+NNO
      INING=NOP5(IA+1)
      J1=1
      IF(INING.EQ.2) J1=4
      DO 7 J=1,3
      K=NONO(J)
    7 IFRO(K)=NOP5(IA+J1+J)
      IA=IA+NMAE
    8 CONTINUE
      GO TO 20
   10 CONTINUE
      DO 12 I=1,NE
      NMAE=NOP5(IA+2)
      NNO=NOP5(IA+4)
      IA=IA+4+NNO
      NPO=NOP5(IA+1)
      IF(NMAE.NE.0) GO TO 13
      IA=IA+1+NPO
      GO TO 12
   13 CONTINUE
      DO 15 J=1,3
   15 NONO(J)=NOP5(IA+1+J)
      IA=IA+NPO+1
      INING=NOP5(IA+1)
      J1=1
      IF(INING.EQ.2) J1=4
      DO 16 J=1,3
      K=NONO(J)
   16 IFRO(K)=NOP5(IA+J1+J)
      IA=IA+NMAE
   12 CONTINUE
   20 CONTINUE
      NP1=0
      NBAND=0
      LDEP=0
      DO 17 I=1,NP
      KK=NEVE(I+1)-NEVE(I)
      IF(NBAND.LE.KK) NBAND=KK
      NF=IFRO(I)
      IF(NF.NE.0) GO TO 17
      LDEP=LDEP+KK
      NP1=NP1+1
   17 CONTINUE
      DO 18 I=1,NP
   18 IFRO(NP+2-I)=IFRO(NP+1-I)
      IFRO(1)=NBAND
      END
