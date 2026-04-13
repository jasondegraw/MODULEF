      SUBROUTINE INSTRI(NE,ELMSUP,NBELMS,NQ)

C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INSERE L'ELEMENT NQ DANS LE TABLEAU TRIE ELMSUP.
C ---
C
C IN : 
C -- 
C NE     : NOMBRE D'ELEMENTS DE LA TRIANGULATION DE DEPART.
C NQ     : NUMERO DU QUADRANGLE A SUPPRIMER.
C
C IN/OUT :
C ------
C ELMSUP : TABLEAU, TRIE PAR ORDRE CROISSANT,DES NUMEROS DES QUADRANGLES
C          A SUPPRIMER.
C NBELMS : NOMBRE DE QUADRANGLES A SUPPRIMER.
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

      INTEGER NE,NBELMS
      INTEGER ELMSUP(NE)
      INTEGER NQ

      K = 1
 5    CONTINUE
      IF ((NQ.GT.ELMSUP(K)).AND.(K.LE.NBELMS)) THEN
         K = K + 1
         GOTO 5
      ENDIF

      NBELMS = NBELMS + 1

      DO 10 I = NBELMS,K+1,-1
         ELMSUP(I) = ELMSUP(I-1)
 10   CONTINUE

      ELMSUP(K) = NQ

      END
