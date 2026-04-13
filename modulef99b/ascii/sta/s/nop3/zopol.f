      SUBROUTINE ZOPOL(NU,NUT,NUI,NTI,NTTI,N,NT,IJ,NT1,NT2,IND)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP ZOPOL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     CALCUL DES ELEMENTS TOPOLOGIQUES
C PARAMETRES D ENTREE
C     NU -NU(IJ,**) NUMERO DE SOMMETS (NUM.GLOBALE)
C     N -NOMBRE DE NOEUDS (LOCAL)
C     NT -NOMBRE D ELEMENTS (LOCAL)
C     NT1 -PREMIER INDICE DES NUMERO D ELEMENTS
C     NT2 -DEUXIEME INDICE DES NUMERO D ELEMENTS
C PARAMETRES DE SORTIE
C     NUT -VOIR MUT DANS GEOTET
C     NUI -VOIR MUI DANS GEOTET
C     NTI -VOIR MTI DANS GEOTET
C     NTTI -VOIR MTTI DANS GEOTET
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C PROGRAMMEUR: MARROCCO.A  IRIA.LABORIA     JAN 1978
C
C ......................................................................
      DIMENSION NU(IJ,*),NUT(*),NUI(*),NTI(*),NTTI(*)
      DO 105 I=1,N
      NTTI(I)=0
  105 NTI(I)=0
      DO 200 J=NT1,NT2
      DO 200 K=1,IJ
      I=NU(K,J)-IND
  200 NTI(I)=NTI(I)+1
      DO 100 I=2,N
  100 NTTI(I)=NTTI(I-1)+NTI(I-1)
      DO 101 I=1,N
  101 NTI(I)=0
      DO 102 J=NT1,NT2
      DO 102 K=1,IJ
      I=NU(K,J)-IND
      NTI(I)=NTI(I)+1
      I1=NTTI(I)+NTI(I)
      NUT(I1)=J
  102 NUI(I1)=K
      END
