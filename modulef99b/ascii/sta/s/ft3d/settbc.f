      SUBROUTINE SETTBC(R,V,B,I1,I2,RES)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT :   FORCE LA  TABLE DE COULEUR  R,V,B (0...1) ENTRE LES INDICES
C                     I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C  RENVOIE:     SI TABLE COULEUR     MODIFIABLE RES=0
C  RENVOIE:     SI TABLE COULEUR NON MODIFIABLE RES=-1
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER I1,I2,RES
      REAL R(I2-I1+1),V(I2-I1+1),B(I2-I1+1)
      INTEGER IBID(2)
C
      CALL PERFGN(26,R,V,B,I1,I2,RES,IBID,' ')
      END
