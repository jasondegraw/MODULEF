      SUBROUTINE FUSIOD(NTDL ,NCI  ,NC   ,VVP3,VVP4,
     +                  EIMIN,EIMAX,NEBER,VV3 ,VV4 ,
     +                  NROOTC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FUSION DES TABLEAUX VVP3 ET VV3 SELON LES VALEURS CROISSANTES
C ----- COMPRISES ENTRE EIMIN EIMAX DANS VV3
C       VVP4 ET VV4 FUSIONNENT DANS VV4 SELON VV3
C
C PARAMETRES D ENTREE :
C ---------------------
C NTDL  : DIMENSION DE VV3 ET VVP3 , 2-EME DE VV4 ET VVP4
C NCI   : VALEUR MAX DU 1-ER INDICE DE VV4
C NC    : VALEUR MAX DU 1-ER INDICE DE VVP4
C VVP3  : TABLEAU DES VALEURS PROPRES A FUSIONNER DANS VV3
C         SUIVI DES BORNES D ERREUR SI NEBER>0
C VVP4  : TABLEAU DES VECTEURS PROPRES ASSOCIES A VVP3
C EIMIN : VALEUR MINIMALE ADMISE
C EIMAX : VALEUR MAXIMALE ADMISE
C NEBER : 0 PAS DE CALCUL DES BORNES D ERREUR , >0 SINON
C
C PARAMETRES DONNEE ET RESULTAT :
C --------------------------------
C VV3   : TABLEAU DES VALEURS PROPRES A FUSIONNER DANS VV3
C         SUIVI DES BORNES D ERREUR SI NEBER>0
C VV4   : TABLEAU DES VECTEURS PROPRES ASSOCIES A VV3
C
C PARAMETRE RESULTAT :
C --------------------
C NROOTC: NBRE DE VALEURS FUSIONNEES ENTRE EIMIN ET EIMAX
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C AUTEUR : A.PERRONNET LAN189 ET IRIA PARIS JANVIER 1979
C AUTEUR : A.PERRONNET ANALYSE NUMERIQUE PARIS ET INRIA NOVEMBRE 1989
C ......................................................................
      COMMON/ UNITES / LECTEU,IMPRIM,FILUNI(30)
      DOUBLE PRECISION VV3,VV4,VVP3,VVP4,ER,EI,EIM,DINFO
      DIMENSION VV3(*),VV4(NTDL,*),VVP3(*),VVP4(NTDL,*)
C
      NROOTC = 0
      IF (NC.EQ.1) NC = 0
C
CCC      WRITE(IMPRIM,*) ' ENTREE FUSIOD: NBVV3=',NCI,' NBVVP3=',NC
CCC      WRITE(IMPRIM,19000) (I,VV3(I),I=1,NCI)
CCC      WRITE(IMPRIM,19000) (I,VVP3(I),I=1,NC)
C
      DO 10 I=1,NCI
C
C        RECHERCHE DE LA PLUS PETITE VALEUR PROPRE COMPRISE
C        ENTRE EIMIN ET EIMAX
         N   = 0
         EIM = EIMAX + EIMAX
C
C        DANS LE TABLEAU VV3
         DO 1 J=I,NCI
            EI = VV3(J)
            IF( EI .GE. EIMIN .AND. EI .LE. EIMAX ) THEN
               IF( EI .LE. EIM ) THEN
                  EIM = EI
                  N   = J
               ENDIF
            ENDIF
    1    CONTINUE
C
         IF( NC .GT. 0 ) THEN
C           DANS LE TABLEAU VVP3
            DO 2 J=1,NC
               EI = VVP3(J)
               IF( EI .GE. EIMIN .AND. EI .LE. EIMAX ) THEN
                  IF( EI .LE. EIM ) THEN
                     EIM = EI
                     N   = -J
                  ENDIF
               ENDIF
    2       CONTINUE
         ENDIF
C
C        PERMUTATION DE LA VALEUR , DE LA BORNE D ERREUR ,
C        DU VECTEUR ASSOCIE
         EI = VV3(I)
         IF(NEBER.GT.0) ER = VV3(I+NCI)
         IF( N .EQ. 0 ) THEN
C
C           PLUS DE VALEUR ENTRE EIMIN ET EIMAX
            GOTO 4
C
         ELSE IF( N .LT. 0 ) THEN
C
C           LA VALEUR  EST DANS LE TABLEAU VVP3
            N = -N
            VV3 (I) = VVP3(N)
            VVP3(N) = EI
            IF(NEBER.GT.0) THEN
               VV3(I+NCI) = VVP3(N+NC)
               VVP3(N+NC) = ER
            ENDIF
            DO 7 J=1,NTDL
               EI        = VV4(J,I)
               VV4(J,I)  = VVP4(J,N)
               VVP4(J,N) = EI
    7       CONTINUE
            NROOTC = NROOTC + 1
            GOTO 10
C
         ELSE
C
C           LA VALEUR EST DANS VV3
            VV3(I) = VV3(N)
            VV3(N) = EI
            IF(NEBER.GT.0) THEN
               VV3(I+NCI) = VV3(N+NCI)
               VV3(N+NCI) = ER
            ENDIF
            DO 9 J=1,NTDL
               EI       = VV4(J,I)
               VV4(J,I) = VV4(J,N)
               VV4(J,N) = EI
    9       CONTINUE
            NROOTC = NROOTC + 1
         ENDIF
   10 CONTINUE
C
    4 IF (NC.EQ.0) NC = 1
C
CCC      WRITE(IMPRIM,19000) (I,VV3(I),I=1,NROOTC)
CCC19000 FORMAT(' FUSIOD:VALEURS PROPRES'/5(I5,' :',G14.6))
      END
