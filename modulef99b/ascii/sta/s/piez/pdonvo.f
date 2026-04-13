      SUBROUTINE PDONVO(VOL,C,NOTEL)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            S.P. PDONVO
C            -------------
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CET UTILITAIRE CALCULE LA MATRICE GENERALISEE D'ELASTICITE
C  ----   EN TENANT COMPTE DE LA PIEZOELECTRICITE
C
C  PARAMETRES D'ENTREE
C  --------------------
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C   NOTEL   : 1   LES TENSEURS SONT DONNES DANS LE REPERE X,Y,Z
C             101 IDEM 1 MAIS VOL(22) AU LIEU DE VOL(11)
C             2   TENSEURS A CHANGER DE REPERE 
C             102 IDEM 2 MAIS VOL(90) AU LIEU DE VOL(45) 
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   C       : LE RESULTAT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  TECHSONIC      TEL : 93 74 94 71 
C ...................................................................
      DOUBLE PRECISION VOL(*),C(9,9)
      INTEGER IV1(45),IV2(45),IV3(11),IV4(11)
      DATA IV1/1,1,1,1,1,1,2,2,2,2,2,3,3,3,3,4,4,4,5,5,6,
     +         1,2,3,4,5,6,1,2,3,4,5,6,1,2,3,4,5,6,
     +         1,1,1,2,2,3/
      DATA IV2/1,2,3,4,5,6,2,3,4,5,6,3,4,5,6,4,5,6,5,6,6,
     +         1,1,1,1,1,1,2,2,2,2,2,2,3,3,3,3,3,3,
     +         1,2,3,2,3,3/
      DATA IV3/1,1,1,3,4,6,5,1,3,7,9/
      DATA IV4/1,2,3,3,4,6,7,9,9,7,9/
C  INITIALISATION A ZERO DE LA MATRICE C
      CALL AZEROD(9,9,1,C)
C  AFFECTATION DES COEFFICIENTS D'ELASTICITE ET DE PIEZO
C---cEij = C(i,j) / (t[e])ij = C(i,6+j) / EpsSij = C(6+i,6+j)

C -- TENSEURS DANS UN AUTRE REPERE QUE (X,Y,Z)
      IF (NOTEL.EQ.2  .OR.  NOTEL.EQ.102) THEN     
         DO 10 IV=1,21
 10         C(IV1(IV),IV2(IV)) = VOL(IV)
         DO 12 IV=22,39
 12         C(IV1(IV),IV2(IV)+6) = VOL(IV)
         DO 14 IV=40,45
 14         C(6+IV1(IV),6+IV2(IV)) = VOL(IV)

C -- TENSEURS DANS LE REPERE (X,Y,Z)
      ELSE IF (NOTEL.EQ.1  .OR. NOTEL.EQ.101) THEN
         DO 16 IV=1,11
 16         C(IV3(IV),IV4(IV)) = VOL(IV)
         C(8,8) = C(7,7)
         C(2,9) = C(1,9)
         C(4,8) = C(5,7)
         C(5,5) = C(4,4)
         C(2,3) = C(1,3)
         C(2,2) = C(1,1)
      END IF  
          
C---SYMETRISATION DE LA MATRICE C
      DO 20 I=1,9
         DO 20 J=1,I
 20           C(I,J)=C(J,I)
C
      RETURN
      END
