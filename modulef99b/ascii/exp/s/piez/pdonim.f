      SUBROUTINE PDONIM(VOL,C)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            S.P. PDONIM
C            ------------
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CET UTILITAIRE CALCULE LA PARTIE IMAGINAIRE DE
C  ----   LA MATRICE GENERALISEE D'ELASTICITE
C         EN TENANT COMPTE DE LA PIEZOELECTRICITE
C
C  PARAMETRES D'ENTREE
C  --------------------
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   C       : LE RESULTAT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ...................................................................
       DOUBLE PRECISION VOL(*),C(9,9)
C--INITIALISATION A ZERO DE LA MATRICE C
        CALL AZEROD(9,9,1,C)
C--AFFECTATION DES COEFFICIENTS D'ELASTICITE ET DE PIEZOELECTRICITE 
C---CEIJ = C(I,J)
        C(1,1)=VOL(31)
        C(1,2)=VOL(32)
        C(1,3)=VOL(33)
        C(2,2)=VOL(34)
        C(2,3)=VOL(35)
        C(3,3)=VOL(36)
        C(4,4)=VOL(37)
        C(5,5)=VOL(38)
        C(6,6)=VOL(39)

C---(T[E])IJ = C(I,6+J)
        C(1,7)=VOL(40)
        C(1,8)=VOL(46)
        C(1,9)=VOL(52)
        C(2,7)=VOL(41)
        C(2,8)=VOL(47)
        C(2,9)=VOL(53)
        C(3,7)=VOL(42)
        C(3,8)=VOL(48)
        C(3,9)=VOL(54)
        C(4,7)=VOL(43)
        C(4,8)=VOL(49)
        C(4,9)=VOL(55)
        C(5,7)=VOL(44)
        C(5,8)=VOL(50)
        C(5,9)=VOL(56)
        C(6,7)=VOL(45)
        C(6,8)=VOL(51)
        C(6,9)=VOL(57)

C---EPSSIJ = C(6+I,6+J)
        C(7,7)=VOL(58)
        C(8,8)=VOL(59)
        C(9,9)=VOL(60)
C--SYMETRISATION DE LA MATRICE C
        DO 11 I=1,9
           DO 10 J=1,I
              C(I,J)=C(J,I)
 10        CONTINUE
 11     CONTINUE
C
        RETURN
        END
