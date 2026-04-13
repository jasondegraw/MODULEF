      SUBROUTINE NRMVCT(V1,V)
      REAL V1(3),V(3)
C     NORMALISATION DU VECTEUR V1       V=V1/MODUL(V1)
      REAL D
C
      D=SQRT(V1(1)*V1(1)+V1(2)*V1(2)+V1(3)*V1(3))
      IF(D.EQ.0.)THEN
        V(1)=V1(1)
        V(2)=V1(2)
        V(3)=V1(3)
C        PRINT*,'NRMVCT: ERREUR VECTEUR DE MODULE=0'
      RETURN
      ENDIF
      V(1)=V1(1)/D
      V(2)=V1(2)/D
      V(3)=V1(3)/D
      END
