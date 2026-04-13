      SUBROUTINE INQTBC(R,V,B,I1,I2)
      INTEGER I1,I2
      REAL R(*),V(*),B(*)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT :  RETOURNE DANS R,V,B) (0...1) LA  TABLE DE COULEUR  COURANTE
C                     ENTRE LES INDICES I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      INTEGER IBID(2)

      CALL PERFGN(27,R,V,B,I1,I2,0,IBID,' ')
      END
