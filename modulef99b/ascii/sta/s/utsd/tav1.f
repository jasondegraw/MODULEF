      SUBROUTINE TAV1(NE,NP,NCOPNP,NOP5,LNEC,NEVE)
C  *****************************************************************
C
C         SUBROUTINE TAV1
C
C  *****************************************************************
C
C  BUT
C  -----------
C  DETERMINE LE TABLEAU NEVE POUR LA CONSTRUCTION DES TABLEAUX NECN,NVOI
C  NEVE(1)=0
C  NEVE(I+1)-NEVE(I)=NOMBRE D'ELEMENTS QUI CONTIENNENT LE SOMMET I
C  PARAMETRES D'ENTREE:
C  -----------------------
C  NE     : NOMBRE D'ELEMENTS
C  NP     : NOMBRE DE SOMMETS
C  NCOPNP : =1 NOEUDS ET POINTS COINCIDENT PARTOUT
C           =0 SINON
C  NOP5   : TABLEAU NOP5 DE LA  S.D NOPO
C  PARAMETRES DE SORTIE:
C  -----------------------
C  LE TABLEAU NEVE
C  LNEC   : LONGUEUR DU TABLEAU NECN
C
C  ****************************************************************
C  PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                IAN-CNR , PAVIA  DECEMBRE 1983
C  ****************************************************************
      DIMENSION NOP5(*),NEVE(*)
      LL=NP+1
      DO 1 I=1,LL
      NEVE(I)=0
    1 CONTINUE
      IA=0
      IF(NCOPNP.NE.1) GO TO 4
      DO 2 I=1,NE
      NNO=NOP5(IA+4)
      NMAE=NOP5(IA+2)
      DO 3 J=1,3
      NONO=NOP5(IA+4+J)+1
      NEVE(NONO)=NEVE(NONO)+1
    3 CONTINUE
      IA=IA+NNO+NMAE+4
    2 CONTINUE
      GO TO 7
    4 CONTINUE
      DO 6 I=1,NE
      NNO=NOP5(IA+4)
      NMAE=NOP5(IA+2)
      IA=IA+4+NNO
      NPO=NOP5(IA+1)
      DO 5 J=1,3
      NONO=NOP5(IA+1+J)+1
    5 NEVE(NONO)=NEVE(NONO)+1
    6 IA=IA+NPO+NMAE+1
    7 CONTINUE
      DO 8 I=1,NP
      NEVE(I+1)=NEVE(I+1)+NEVE(I)
    8 CONTINUE
      LNEC=NEVE(LL)
      END
