      SUBROUTINE DRMS1D(NDSM,LB1,LB2,JL1,JL2,LTBND,BND,LTB,B,LTA,MU,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       SP DRMS1D
C                      ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EFFECTUER  B=B-A*BND LORS DES NDSM DESCENTES DE A*X=L*TL*X=B
C ----- SOUSTRAIRE A LA PAGE LB1+1 LB2,LB1+1 LB2 DE B LE PRODUIT DES
C       PAGES LB1+1 LB2,JL1+1 JL2 DE B PAR CELLE DE A
C       VERSION DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NDSM  : NBRE DE SECONDS MEMBRES
C LB1   : NO LIGNE PRECEDANT LA 1-ERE DE LA PAGE DE B A TRAITER
C LB2   : NO DERNIERE LIGNE DE LA PAGE DE B A TRAITER
C JL1   : NO COLONNE PRECEDANT LA 1-ERE DE LA PAGE DE B A TRAITER
C JL2   : NO DERNIERE COLONNE DE LA PAGE DE B A TRAITER
C LTBND : NO DE LA COLONNE PRECEDANT LA PAGE DE BND
C BND   : PAGE NON 'DIAGONALE' DE B (ELLE EST A SOUSTRAIRE DE B APRES*A)
C LTB   : NO DE LA COLONNE PRECEDANT LA PAGE DE B
C B     : PAGE DE B DONT ON FAIT LA DESCENTE
C LTA   : NO DERNIER COEFFICIENT AVANT LA PAGE DE A
C MU    : POINTEUR SUR LES COEFFICIENTS DIAGONAUX DE A
C A     : PAGE DE A EN M.C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA FEVRIER 1978
C ......................................................................
      DOUBLE PRECISION S,B,BND,A
      DIMENSION B(NDSM,*),BND(NDSM,*),A(*),MU(*)
C
      I1=LB1+1
      J1=JL1+1
      MU1=MU(I1)
            DO 1 I=I1,LB2
            MU2=MU(I+1)
            JMI=I-MU2+MU1+1
            J2=MAX0(JMI,J1)
            IF(J2.GT.JL2) GOTO 7
            IA0=MU2-I+J2-LTA
            IBND0=J2-LTBND
            IB0=I-LTB
                 DO 3 K=1,NDSM
                 S=0.D0
                 IBND=IBND0
                 IA=IA0
                      DO 2 J=J2,JL2
                      S=S+A(IA)*BND(K,IBND)
                      IA=IA+1
                      IBND=IBND+1
    2                 CONTINUE
                 B(K,IB0)=B(K,IB0)-S
    3            CONTINUE
    7       MU1=MU2
    1       CONTINUE
      END
