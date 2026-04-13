      SUBROUTINE AKHH61(AKHH64,I,J,PA,N,MAT1,MAT2,A)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PARTITIONNEMENT ENTRE LES INDICES I ET J EN VUE DU TRI .
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      INTEGER MAT1,MAT2
      INTEGER I,J,AKHH64,MI,U,V,PA
      EXTERNAL AKHH64
      DIMENSION A(*),MAT1(*),MAT2(*)
      PA=I
      IF(J.LE.I) GO TO 5000
      MI=(I+J)/2
      U=I
      V=J+1
      IF(AKHH64(A(J),A(MI)).LT.0) CALL AKHH63(J,MI,N,MAT1,MAT2,A)
      IF(AKHH64(A(J),A(I)).LT.0) CALL AKHH63(J,I,N,MAT1,MAT2,A)
      IF(AKHH64(A(I),A(MI)).LT.0) CALL AKHH63(I,MI,N,MAT1,MAT2,A)
C   TANT QUE U < V REPETER .
 1000 IF(U.GE.V) GO TO 2000
C   BOUCLE SUR U .
 1100 CONTINUE
      U=U+1
      IF(AKHH64(A(U),A(I)).LT.0) GO TO 1100
C   BOUCLE SUR V .
 1200 CONTINUE
      V=V-1
      IF(AKHH64(A(V),A(I)).GT.0) GO TO 1200
      CALL AKHH63(U,V,N,MAT1,MAT2,A)
      GO TO 1000
 2000 IF(U.GT.V) CALL AKHH63(U,V,N,MAT1,MAT2,A)
      U=MIN(U,V)
      CALL AKHH63(I,U,N,MAT1,MAT2,A)
      PA=U
 5000 RETURN
      END
