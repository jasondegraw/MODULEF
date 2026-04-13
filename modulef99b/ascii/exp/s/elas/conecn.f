      SUBROUTINE CONECN(NOP5,NELE,LNECN,NECN,NE,NCOPNP)
C ******************************************************** C
C                  S.P.CONECN                              C
C                  ----------                              C
C                                                          C
C ******************************************************** C
C                                                          C
C BUT  : CONSTRUCTION DU TABLEAU NECN                      C
C ---                                                      C
C                                                          C
C PARAMETRES D ENTREE:                                     C
C -------------------                                      C
C   NOP5: (CFR. S.D.E. NOPO)                               C
C   NELE: NELE(1)=0                                        C
C        NELE(I+1)-NELE(I)=NBRE D ELEMENTS QUI CONTIENNENT C
C         LE NOEUD I. (CFR. S.P. TAVOI1)                   C
C  LNECN: NBRE DE MOTS DU TABLEAU NECN.(CFR. S.P.TAVOI1)   C
C     NE: NBRE TOTAL D ELEMENTS                            C
C NCOPNP: =1 => COINCIDANCE DE NOEUDS ET POINTS PARTOUT    C
C         =0    SINON                                      C
C                                                          C
C PARAMETRES RESULTATS                                     C
C --------------------                                     C
C   NECN: POUR CHAQUE NOEUD I, DONNE LA LISTE DES          C
C         ELEMENTS QUI LE CONTIENNENT.                     C
C         SI K=NELE(I) => NECN(K+L)=NUMERO DU L-IEME       C
C         ELEMENT CONTENANT LE NOEUD I.                    C
C ******************************************************** C
C                                                          C
C  PROGRAMMEURS: LUCIA DELLA CROCE- DONATELLA MARINI       C
C                IAN-CNR  PAVIA  MAI 1981              C
C ******************************************************** C
      DIMENSION NOP5(*),NELE(*),NECN(*)
      DO 1 I=1,LNECN
    1 NECN(I)=0
      IA=0
      DO 14 IE=1,NE
      NNO=NOP5(IA+4)
      NMAE=NOP5(IA+2)
      DO 12 J=1,NNO
      L=1
      NONO=NOP5(IA+4+J)
      NIN=NELE(NONO)
   10 IF(NECN(NIN+L).EQ.0) GO TO 11
      L=L+1
      GO TO 10
   11 NECN(NIN+L)=IE
   12 CONTINUE
      IF(NCOPNP.EQ.1) GO TO 13
      NPO=NOP5(IA+5+NNO)
      IA=IA+NNO+NPO+NMAE+5
      GO TO 14
   13 IA=IA+NNO+NMAE+4
   14 CONTINUE
      END
