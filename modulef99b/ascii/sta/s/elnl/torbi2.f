      SUBROUTINE TORBI2(CS1,CS2,CS3,DCPLAS,OMEGA,PDLAM
     +                  ,RO,NOP,B,DQN,DQNM1,NUPR,GRAD)
C *********************************************************************
C                  SOUS-PROGRAMME TORBI2
C                  ---------------------
C *********************************************************************
C   BUT : CALCUL DU SUIVANT VECTEUR Q ET DE LA SUITE
C         DE CONVERGENCE VERS LES CONTRAINTES(TORSION
C         ELASTOPLASTIQUE) OU VERS LES GRADIENTS DES
C         VITESSES(FLUIDE DE BINGHAM).ELEMENT TRIA2P1D.
C         CE SOUS PROGRAMME EST APELLE  PAR LE MODULE TORBIN.
C *********************************************************************
C   PROGRAMMEUR : RODRIGUEZ IGLESIAS ,CARMEN
C   -----------   UNIV.SANTIAGO DE COMPOSTELA.ESPAGNE
C                 MARS 1983
C *********************************************************************
C   PARAMETRES :
C   ----------
C   CS1,CS2,CS3         : COORDONNEES DES SOMMETS 1,2,3
C   DCPLAS              : CONSTANTE INTERVENANT DANS LE CRITERE
C                         DE PLASTICITE
C   OMEGA,PDLAM,RO      : PARAMETRES POUR L'ALGORITHME
C   NOP                 : TABLEAU DES NUMEROS DES NOEUDS
C                         DE L'ELEMENT
C   B                   : POTENTIEL DE CONTRAINTES(TORS.ELAST.)
C                         OU VITESSES(FLU. DE BINGHAM) DANS LES
C                         NOEUDS DE CHAQUE ELEMENT
C   DQN                 : VECTEUR Q PRECEDENT
C   DQNM1               : VECTEUR Q NOUVEAU
C   NUPR                : NUMERO DU PROBLEME A TRAITER:
C                   = 1 : TORSION ELASTOPLASTIQUE
C                   = 2 : FLUIDE DE BINGHAM
C   GRAD                : VECTEUR DE CONVERGENCE VERS LES
C                         CONTRAINTES(TORSION ELASTOPLASTIQUE)
C                         OU VERS LES GRADIENTS DES VITESSES(BINGHAM)
C *********************************************************************
      DIMENSION CS1(*),CS2(*),CS3(*),NOP(*),B(*),DQN(*),DQNM1(*)
     +,XMAT(6),GRAD(*)
      XMAT(1)=CS2(2)-CS3(2)
      XMAT(2)=CS3(2)-CS1(2)
      XMAT(3)=CS1(2)-CS2(2)
      XMAT(4)=CS3(1)-CS2(1)
      XMAT(5)=CS1(1)-CS3(1)
      XMAT(6)=CS2(1)-CS1(1)
      DET=XMAT(6)*XMAT(2)-XMAT(5)*XMAT(3)
      GRAD(1)=(B(NOP(1))*XMAT(1)+B(NOP(2))*XMAT(2)+
     +B(NOP(3))*XMAT(3))/DET
      GRAD(2)=(B(NOP(1))*XMAT(4)+B(NOP(2))*XMAT(5)+
     +B(NOP(3))*XMAT(6))/DET
      DQNM1(1)=GRAD(1)+PDLAM*DQN(1)
      DQNM1(2)=GRAD(2)+PDLAM*DQN(2)
      GO TO(1,2),NUPR
C
C   MISE AU JOUR DU MULTIPLICATEUR DE LAGRANGE POUR
C   LE PROBLEME DE LA TORSION ELASTOPLASTIQUE
C   -----------------------------------------------
    1 CALL TORSEL(DQNM1,PDLAM,OMEGA,DCPLAS)
      GO TO 3
C
C   MISE AU JOUR DU MULTIPLICATEUR DE LAGRANGE
C   POUR LE PROBLEME DU FLUIDE DE BINGHAM
C   ------------------------------------------
    2 CALL FLUBIN(DQNM1,PDLAM,OMEGA,DCPLAS)
    3 DO 4 K=1,2
    4 DQNM1(K)=RO*DQNM1(K)+(1.-RO)*DQN(K)
      END
