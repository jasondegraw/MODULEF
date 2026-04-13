      SUBROUTINE ALDYDL (M,P)
C-----------------------------------------------------------------------
C     BUT : DETRUIRE  UN TABLEAU
C-----------------------------------------------------------------------
C     IN : M(1:LM) TABLEAU DANS LEQUEL ON VEUT DETRUIRE LE SOUS TABLEAU
C           P       ADRESSE DU TABLEAU DANS M
C    OUT:
C         P = 0
C-----------------------------------------------------------------------
C    PROGRAMMEUR F.HECHT INRIA LE 13/05/1985
C    BUG SETI CORRIGE
C  ------------
      INTEGER NNN,IOUT
      PARAMETER (NNN=5,IOUT=6)
      INTEGER M(*),P
      INTEGER I,J,I0
      LOGICAL ERREUR
       
      IF(P.LE.0)RETURN
      I = P - 4
      IF(M(NNN).GE.3) WRITE (M(IOUT),*) ' DL AT ',P
      IF ( M(I).LE.0  .OR.  M(I+1).LE.0  .OR.  M(I+1).GE.M(2) ) THEN
        ERREUR = .TRUE.
      ELSE
        ERREUR = I.NE.ABS( M( M(I+1) ) )
      ENDIF
      IF(.NOT.ERREUR ) THEN
        IF(M(I+2).GT.0) THEN
          M(I+2)=M(I+2)-1
          P=0
          RETURN
        ENDIF
        P = 0
        M(I)   = - M(I)
        M(   I+2) = M(3)
        M(M(3)+3) = I
        M(I+3) = 1
        M(3)   = I
        I0 = M(I+1)
        IF(M(I0).LT.0) THEN
C         WRITE (M(IOUT),*) ' LE PRECEDENT EST LIBRE ',I0,M(I0)
         I = - M( I0 )
C        ON DETRUIT LES CHAINAGES LIBRE DE M(I0)
         M(M(I+2)+3) = M(I+3)
         M(M(I+3)+2) = M(I+2)
C        ON DETRUIT LES CHAINAGES
         M(I0) = M(I)
         IF(-M(I).LE.M(2)) M(-M(I)+1) = I0
        ELSE
         I0 = I
        ENDIF
        I =  - M( I0 )
C       TEST SI LE SUIVANT N'EST PAS LA FIN DU TABLEAU 
        IF(I.LE.M(2)) THEN
          IF(M(I).LT.0) THEN
C         WRITE (M(IOUT),*) ' LE SUIVANT EST LIBRE ',I0,I,(M(I+J),J=0,3)
C           ON DETRUIT LES CHAINAGES LIBRE DE M(I0)
            M(M(I+2)+3) = M(I+3)
            M(M(I+3)+2) = M(I+2)
C           ON DETRUIT LES CHAINAGES
            M(I0) = M(I)
            IF(-M(I).LT.M(2)) M(-M(I)+1) = I0
          ENDIF
        ENDIF
      ELSE
        IF(M(NNN).NE.0) WRITE (M(IOUT),*)'WARNING ALDYDL THERE IS'
     &                   ,' NO ARRAY AT ',P,M(I)
      ENDIF
      END
