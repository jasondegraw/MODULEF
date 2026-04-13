      SUBROUTINE TORBI4(GRAD,NE,NETMA,NPLAS,DCPLAS,NUPR)
C *********************************************************************
C                  SOUS PROGRAMME TORBI4
C                  ---------------------
C *********************************************************************
C   BUT : CALCUL DES ELEMENTS PLASTIQUES A PARTIR DES DERNIERES
C         CONTRAINTES(TORSION ELASTOPLASTIQUE) OU DES GRADIENTS
C         DES VITESSES(FLUIDE DE BINGHAM)
C         CE SOUS-PROGRAMME EST APPELLE PAR LE MODULE TORBIN
C *********************************************************************
C   PROGRAMMEUR : RODRIGUEZ IGLESIAS ,CARMEN
C   -----------   UNIV.SANTIAGO DE COMPOSTELA.ESPAGNE
C                 MARS 1983
C *********************************************************************
C   PARAMETRES :
C   ----------
C   GRAD                : TABLEAU DES DERNIERES CONTRAINTES(TORS.
C                         ELASTOPLASTIQUE) OU DES GRADIENTS DES
C                         VITESSES (BINGHAM)
C   NE                  : NOMBRE DES ELEMENTS
C   NETMA               : TABLEAU DES ELEMENTS PLASTIQUES
C                         EN SORTIE
C   NPLAS               : NOMBRE DES ELEMENTS PLASTIQUES
C   DCPLAS              : CONSTANTE INTERVENANT DANS LE CRITERE DE
C                         PLASTICITE
C   NUPR                : NUMERO DU PROBLEME A TRAITER:
C                   = 1 : TORSION ELASTOPLASTIQUE
C                   = 2 : FLUIDE DE BINGHAM
C ********************************************************************
      DIMENSION GRAD(*),NETMA(*)
      NPLAS=0
      DO 1 I=1,NE
      SNOR=(GRAD(2*I-1)**2+GRAD(2*I)**2)**0.5
      IF(SNOR-(2-NUPR)*(DCPLAS-0.01*DCPLAS-0.01)-0.01) 2,2,3
    2 NETMA(I)=0
      GO TO 1
    3 NETMA(I)=1
      NPLAS=NPLAS+1
    1 CONTINUE
      END
