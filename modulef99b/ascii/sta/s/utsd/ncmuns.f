      FUNCTION NCMUNS(I,J,MU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     UTILITAIRE NCMUNS
C                     -----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : NCMUNS=ADRESSE DANS LE PROFIL DE A NON SYMETRIQUE DU COEFFICIENT
C ----- A(I,J) POUR MU POINTEUR PAR D.L . MU(1)=0,MU(I+1)=ADRESSE DU
C       I-EME COEFFICIENT DIAGONAL DE A
C       SI LE COEFFICIENT N EST PAS DANS LE PROFIL NCMUNS=0
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: A.PERRONNET LAN189 ET IRIA  PARIS  OCTOBRE 1977
C ......................................................................
C
      DIMENSION MU(*)
C
      IF(I-J) 1,2,3
C
C     ON EST AU-DESSOUS DE LA DIAGONALE
C
    3 MUI=MU(I)
      IH=I-(MU(I+1)-MUI)/2
      IF(J.LT.IH) GOTO 4
      NCMUNS=MUI+J+1-IH
      RETURN
C
C     ON EST SUR LA DIAGONALE
C
    2 NCMUNS=MU(I+1)
      RETURN
C
C     ON EST AU DESSUS DE LA DIAGONALE
C
    1 MUI=MU(J+1)
      IH=J-(MUI-MU(J))/2
      IF(I.LT.IH) GOTO 4
      NCMUNS=MUI-J+I
      RETURN
C
    4 NCMUNS=0
      END
