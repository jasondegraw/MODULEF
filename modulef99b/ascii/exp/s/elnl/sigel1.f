      SUBROUTINE SIGEL1(J,NDIM,NOE,NAJ)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CALCULER LES NUMERO DES NOEUDS DE LA FACE (ARETE)
C ---  NUMERO J DU TETRAHEDRE ( TRIANGLE )
C      SOUS-PROGRAMME APPELLE PAR SIGELA.
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTRE :
C ------------------
C          J         : NUMERO DE LA FACE (ARETE)
C          NDIM      : DIMENSION DE L ESPACE
C          NOE       : TABLEAU DES NUMEROS DES NOEUDS
C PARAMETRE DE SORTIE:
C -------------------
C          NAJ       : TABLEAU DES NOEUS DE LA FACE J
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.M. VIANO REY.SANTIAGO DE COMPOSTELA.1984
C .........................................................
      DIMENSION NOE(*),NAJ(*)
      IF ( NDIM .EQ. 2 ) THEN
C
C  CAS BIDIM
C  ---------
C
      GO TO (3,4,5) J
    3 NAJ(1) = NOE(1)
      NAJ(2) = NOE(2)
      RETURN
    4 NAJ(1) = NOE(2)
      NAJ(2) = NOE(3)
      RETURN
    5 NAJ(1) = NOE(3)
      NAJ(2) = NOE(1)
      RETURN
C
C  CAS TRIDIM
C  ----------
C
      ELSE IF ( NDIM .EQ. 3 ) THEN
      GO TO (6,7,8,9) J
    6 NAJ(1) = NOE(1)
      NAJ(2) = NOE(3)
      NAJ(3) = NOE(2)
      RETURN
    7 NAJ(1) = NOE(1)
      NAJ(2) = NOE(4)
      NAJ(3) = NOE(3)
      RETURN
    8 NAJ(1) = NOE(1)
      NAJ(2) = NOE(2)
      NAJ(3) = NOE(4)
      RETURN
    9 NAJ(1) = NOE(2)
      NAJ(2) = NOE(3)
      NAJ(3) = NOE(4)
      RETURN
      END IF
      END
