      SUBROUTINE CALCRI(V,CSI,S,NU,LL,IRA,ITM,CRIT,NS,NT,NM)
C                    S.P. CALCRI
C                    -----------
C BUT DU S.P. :
C -------------
C CALCULER LA VALEUR DU CRITERE
C (NAVIER-STOKES,BASE A DIVERGENCE NULLE,CONTROLE OPTIMAL)
C PARAMETRES D'ENTREE :
C ---------------------
C V=TABLEAUX DES VARIABLES ''CONTROLE''
C CSI=TABLEAU DES VARIABLES ''ETAT''
C NU,IRA,LL,ITM:TABLEAUX ASSOCIES AU MAILLAGE
C PARAMETRE DE SORTIE :
C --------------------
C CRIT=VALEUR DU CRITERE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : FRANCOIS THOMASSET . LABORIA . SEPTEMBRE 1979 .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION CRIT,AL2,AH1,ALFA,DELTAT,THETA,VISCOS,Z,UI,UJ
      DIMENSION V(*),CSI(*),S(*),NU(6,*),LL(*),IRA(*),NUT(6),
     +AH1(6,6),AL2(6,6),ITM(*)
      COMMON/COMSTO/ALFA
      COMMON/COMPAR/DELTAT,THETA,VISCOS
      CRIT=0.D0
      DO 1 K = 1 , 6
      DO 1 L = 1 , 6
    1 AL2(K,L)=0.D0
      DO 2 JT = 1 , NT
      CALL CALAUX(S,NU,LL,ITM,NUT,JT)
      CALL CALMAT(AH1,AL2)
      DO 3 L = 1 , 6
      J=NUT(L)
      JEQ=IRA(J)
      IF(JEQ.LE.0) GO TO 3
      UJ=V(J)-CSI(JEQ)
      DO 4 K = 1 , 6
      I=NUT(K)
      IEQ=IRA(I)
      IF(IEQ.LE.0) GO TO 4
      UI=V(I)-CSI(IEQ)
      Z=ALFA*AL2(K,L)+VISCOS*AH1(K,L)
      CRIT=CRIT+Z*UI*UJ
    4 CONTINUE
    3 CONTINUE
    2 CONTINUE
      END
