      SUBROUTINE DRMS2D(NDSM,IL1,LB1,LB2,LTB,B,LTA,MU,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       SP DRMS2D
C                      ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EFFECTUER  B=B-A*B LORS DES NDSM DESCENTES DE A*X=L*TL*X=B
C ----- SOUSTRAIRE A LA PAGE(LB1+1 LB2,LB1+1 LB2)DE B LE PRODUIT DES
C       PAGES(LB1+1 LB2,LB1+1 LB2)DE B PAR CELLE DE A
C       VERSION REELLE DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NDSM  : NBRE DE SECONDS MEMBRES
C IL1   : NO DE LA DERNIERE LIGNE TRAITEE DE LA PAGE A
C LB1   : NO LIGNE PRECEDANT LA 1-ERE DE LA PAGE DE B A TRAITER
C LB2   : NO DERNIERE LIGNE DE LA PAGE DE B A TRAITER
C LTB   : NO DE LA LIGNE AVANT CELLE DE LA PAGE B
C B     : PAGE DE B DONT ON FAIT LA DESCENTE
C LTA   : NO DERNIER COEFFICIENT AVANT LA PAGE DE A
C MU    : POINTEUR SUR LES COEFFICIENTS DIAGONAUX DE A
C A     : PAGE DE A EN M.C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA FEVRIER 1978
C ......................................................................
      DOUBLE PRECISION S,A,B
      DIMENSION B(NDSM,*),A(*),MU(*)
C
      IL1=IL1+1
      I1=LB1+1
      MU1=MU(I1)
            DO 1 I=I1,LB2
            MU2=MU(I+1)
            JMI=I-MU2+MU1+1
            J2=MAX0(JMI,IL1)
            IB0=J2-LTB
            IA0=MU2-I+J2-LTA
            IF(J2.EQ.I) GOTO 4
            I2=I-1
                 DO 2 K=1,NDSM
                 S=0.D0
                 IB=IB0
                 IA=IA0
                      DO 3 J=J2,I2
                      S=S+A(IA)*B(K,IB)
                      IA=IA+1
                      IB=IB+1
    3                 CONTINUE
                 B(K,IB)=(B(K,IB)-S)/A(IA)
    2            CONTINUE
            GOTO 7
C
C           LE SEUL COEF NON NUL EST DIAGONAL
C
    4            DO 5 K=1,NDSM
                 B(K,IB0)=B(K,IB0)/A(IA0)
    5            CONTINUE
    7       MU1=MU2
    1       CONTINUE
      END
