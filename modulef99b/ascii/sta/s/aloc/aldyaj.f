      SUBROUTINE ALDYAJ (M,L,P)
C-----------------------------------------------------------------------
C     BUT : AJUSTER LA TAILLE D'UN TABLEAU
C-----------------------------------------------------------------------
C     IN : M(1:LM) TABLEAU DANS LEQUEL ON VEUT ALLOUE DES SOUS TABLEAUX
C           L       NOUVELLE LONGUEUR
C           P       ADRESSE DU TABLEAU DANS M
C-----------------------------------------------------------------------
C    PROGRAMMEUR F.HECHT INRIA LE 13/05/1985
C
      INTEGER NNN,IOUT
      PARAMETER (NNN=5,IOUT=6)
      INTEGER M(*),L,P
      INTEGER I,I1
      IF(L.LE.0) THEN
       WRITE (M(IOUT),*) 'FATAL ERROR ALDYAJ : YOU WANT TO ALLOCATE '
     &       ,'AN ARRAY WITH  NEGATIVE OR NUL SIZE',L
       P=0
       RETURN
      ENDIF
      I = P - 4
      IF(M(I)-P.GE.L+10) THEN
        I1 = P + MAX( L + MOD(L,2) , 10 )
        M(I1)   = M(I)
        M(I1+1) = I
        M(I)    = I1
        IF(M(I1).LT.M(2)) M(M(I1)+1)=I1
        M(I1+2)=0
        M(I1+3)=0
        CALL ALDYDL (M,I1+4)
      ELSEIF(M(I)-P.LT.L) THEN
        WRITE (M(IOUT),*) 'FATAL ERROR ALDYAJ : YOU WANT TO INCREASE'
     &                   ,' THE SIZE OF THE ARRAY OF ADRESS ',P
        WRITE (M(IOUT),*) 'FATAL ERROR ALDYAJ STOP'
        P=0
        RETURN
      ENDIF
      M(I+3) = L
      END
