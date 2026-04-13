       SUBROUTINE DBIP2D(M,XM,IOPT,X,Y,IAN,IASF,IF,IACF,NDCC,KK,
     +                   NDSDE,NOREF)
C ******************************************************************
C
C               SOUS-PROGRAMME DBIP2D
C               ----------------------
C
C *********************************************************************
C BUT : FOURNIR LES DONNEES NECESSAIRES A L ELEMENT P2 DROIT ET
C ---   ISOPARAMETRIQUE
C ....................................................................
C ...................................................................
C  LES PARAMETRES :
C  --------------
C          M,XM   : SUPER TABLEAU DE TRAVAIL
C          IOPT   : NUMERO D OPTION
C                     1 : LES COORDONNES DES MILIEUX DES
C                         COTES SONT CALCULES POUR L ELEMENT DROIT
C                     2 : CALCUL DES EFFORTS SURFACIQUES
C                     3 : CALCUL DES EFFORTS LINEIQUES
C          X,Y    : COORDONNEES DES NOEUDS
C          IAN    : ADRESSE DANS M DES NOS DES NOEUDS DE L ELEMENT
C                   COURANT
C          IASF   : ADRESSE DU TABLEAU QUI CONTIENT LES CARACTERIS
C                   TIQUES DES MATERIAUX
C          IF     : INDCATEUR
C                     1 : LES VALEURS DE F(RESPECT G2)  SONT DONNEES
C                         PAR UNE FONCTION (EFBIHD)
C                     2 : CES VALEURS SONT DANS UNE S.D DE TYPE B
C          IACF   : ADRESSE DANS M DU TABLEAU DE SAUVEGARDE DU COMMON
C                   DE LA S.D B SI IF=2
C          NDCC   : NOMBRE DE SECONDS MEMBRES
C          KK     : NUMERO DE L ARETE REFERENCEE DANS LA NUMEROTA-
C                   TION LOCALE POUR LES INTEGRALES LINEIQUES
C          NDSDE  : NUMERO DU SOUS-DOMAINE
C          NOREF  : NUMERO DE REFERENCE DE L ARETTE
C ---------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU   INRIA
C ---------------------------------------------------------------------
C
      DOUBLE PRECISION XM,EFBIHD
      DIMENSION M(*),XM(*),X(*),Y(*),IP(3)
      DATA IP /2,3,1/
C
      GO TO (1,2,3),IOPT
C
C  COORDONNEES DES  MILIEUX
    1 CONTINUE
C
C
      X(4)=(X(1)+X(2))/2.
      X(5)=(X(2)+X(3))/2.
      X(6)=(X(1)+X(3))/2.
C
      Y(4)=(Y(1)+Y(2))/2.
      Y(5)=(Y(2)+Y(3))/2.
      Y(6)=(Y(3)+Y(1))/2.
         GO TO 100
C
C
    2  CONTINUE
      IAF=M(IACF+14)
            DO  34 K=1,6
                   DO  35 N=1,NDCC
                          GO TO (36,37),IF
   36                     XM((IASF-1)/2+(K-1)*NDCC+N)=
     +                         EFBIHD(-NDSDE,N,X(K),Y(K))
                          GO TO 35
   37                     IND=M(IAN+K)
                        XM((IASF-1)/2+(K-1)*NDCC+N)=XM((IAF-1)/2+(IND-1)
     +                  *NDCC+N)
   35              CONTINUE
   34       CONTINUE
C
      GO TO 100
C
    3  IAG=M(IACF+13)
       IADEB=(IASF-1)/2+3*(KK-1)
       GO TO (510,520),IF
C     G FONCTION
  510            XM(IADEB+1)=EFBIHD(NOREF,0,X(KK),Y(KK))
                 KK1=IP(KK)
                 XM(IADEB+2)=EFBIHD(NOREF,0,X(KK1),Y(KK1))
                 XM(IADEB+3)=EFBIHD(NOREF,0,X(KK+3),Y(KK+3))
                    GO TO 100
C
C  INTEGRATION NUMERIQUE- G DONNEE PAR SES  VALEURES AUX NOEUDS
C
  520               IND=M(IAN+KK)
                    XM(IADEB+1)=XM((IAG-1)/2+IND)
                    KK1=IP(KK)
                    IND=M(IAN+KK1)
                    XM(IADEB+2)=XM((IAG-1)/2+IND)
                    IND=M(IAN+KK+3)
                    XM(IADEB+3)=XM((IAG-1)/2+IND)
  100        RETURN
       END
