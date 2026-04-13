      SUBROUTINE DRMS4D(NDSM,LB1,LB2,LTB,B,LTA,MU,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       SP DRMS4D
C                      ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EFFECTUER  B=B-A*B LORS DES NDSM REMONTEES DE A*X=L*TL*X=B
C ----- SOUSTRAIRE A LA PAGE(LB1+1 LB2,LB1+1 LB2)DE B LE PRODUIT DES
C       PAGES(LB1+1 LB2,LB1+1 LB2)DE B PAR CELLE DE A
C       EN FAIT LE CALCUL DE B(K,J) EST REALISE PUIS A(I,J)*B(K,J)
C       EST RETRANCHE DES LIGNES SUPERIEURES A I
C       VERSION REELLE DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NDSM  : NBRE DE SECONDS MEMBRES
C LB1   : NO LIGNE PRECEDANT LA 1-ERE DE LA PAGE DE B A TRAITER
C LB2   : NO DERNIERE LIGNE DE LA PAGE DE B A TRAITER
C LTB   : NO DE LA DERNIERE COLONNE AVANT LA PAGE B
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
      I1=LB1+1
      LTB1=LTB+1
      I4=LB2+I1
            DO 1 II=I1,LB2
            I=I4-II
C
C           TRAITEMENT DU COEF DIAGONAL DE A
C
            IA0=MU(I+1)
            IA=IA0-LTA
            IB0=I-LTB
            S=1.D0/A(IA)
                 DO 2 K=1,NDSM
                 B(K,IB0)=B(K,IB0)*S
    2            CONTINUE
            IMI=I-IA0+MU(I)+1
            I2=MAX0(IMI,LTB1)
            I3=I-1
            IF(I2.GT.I3) GOTO 1
            IB=IB0
                 DO 3 J=I2,I3
                 IB=IB-1
                 IA=IA-1
                      DO 4 K=1,NDSM
                      B(K,IB)=B(K,IB)-A(IA)*B(K,IB0)
    4                 CONTINUE
    3            CONTINUE
    1       CONTINUE
      END
