      SUBROUTINE DRMS3D(NDSM,LB1,LB2,IL1,IL2,LTBND,BND,LTB,B,LTA,MU,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       SP DRMS3D
C                      ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EFFECTUER  B=B-A*BND LORS DES NDSM REMONTEES DE A*X=L*TL*X=B
C ----- SOUSTRAIRE A LA PAGE(IL1+1 IL2,LB1+1 LB2)DE B LE PRODUIT DE
C       LA PAGE A PAR LES SOLUTIONS DES LIGNES INFERIEURES
C       VERSION REELLE DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NDSM  : NBRE DE SECONDS MEMBRES
C LB1   : NO LIGNE PRECEDANT LA 1-ERE DE LA PAGE DE B A TRAITER
C LB2   : NO DERNIERE LIGNE DE LA PAGE DE B A TRAITER
C IL1   : NO COLONNE PRECEDANT LA 1-ERE DE LA PAGE DE B A TRAITER
C IL2   : NO DERNIERE COLONNE DE LA PAGE DE B A TRAITER
C LTBND : NO DE LA COLONNE PRECEDANT LA PAGE BND
C BND   : PAGE NON 'DIAGONALE' DE B (ELLE EST A SOUSTRAIRE DE B APRES*A)
C LTB   : NO DE LA COLONNE PRECEDANT LA PAGE B
C B     : PAGE DE B DONT ON FAIT LA REMONTEE
C LTA   : NO DERNIER COEFFICIENT AVANT LA PAGE DE A
C MU    : POINTEUR SUR LES COEFFICIENTS DIAGONAUX DE A
C A     : PAGE DE A EN M.C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA FEVRIER 1978
C ......................................................................
      DOUBLE PRECISION BND,B,A
      DIMENSION B(NDSM,*),BND(NDSM,*),A(*),MU(*)
C
      I1=IL1+1
      J1=LB1+1
      MU1=MU(J1)
            DO 1 J=J1,LB2
            MU2=MU(J+1)
            IMI=J-MU2+MU1+1
            IF(IMI.GT.IL2) GOTO 2
            IMI=MAX0(IMI,I1)
            IA=MU2-J+IMI-LTA
            IBND=IMI-LTBND
            IB=J-LTB
                 DO 3 I=IMI,IL2
                      DO 4 K=1,NDSM
                      BND(K,IBND)=BND(K,IBND)-A(IA)*B(K,IB)
    4                 CONTINUE
                 IA=IA+1
                 IBND=IBND+1
    3            CONTINUE
    2       MU1=MU2
    1       CONTINUE
      END
