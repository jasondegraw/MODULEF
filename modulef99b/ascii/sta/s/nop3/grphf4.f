      SUBROUTINE GRPHF4 (NG3,NG4,NBE,NBF,NA,M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                S.P. GRPHF4
C                -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CONSTRUIT LE GRAPHE DES ELEMENTS ADJACENTS A UNE FACE CARRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES EN ENTRE :
C   NG3 , NG4 , NBE , NBF
C        M      TABLEAU DE TRAVAIL DIMENSIONNER AU NB DE FACES
C  PARAMETRES EN SORTIE :
C   NA
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT INRIA
C ......................................................................
      INTEGER NG3(*),NG4(*),NA(2,*),M(NBF)
      INTEGER PF
      I4  = 0
      IFQ = 0
      DO 10 IFA=1,NBF
       I4 = I4 +1
       NFA = NG4( I4 )
       I4 = I4 +1
       NBSF = ABS( NG4(I4) )
       I4 = I4 + NBSF +1
       IF( NBSF .EQ. 4 ) THEN
         IFQ = IFQ +1
         M(  NFA) = IFQ
       END IF
   10 CONTINUE
      NBE1 = NBE + 1
      NBFQ = IFQ
      DO 20 I=1,NBFQ
       DO 20 J=1,2
        NA(J,I) = NBE1
   20 CONTINUE
      I3=0
      DO 40 IE=1,NBE
       I3 = I3 +1
       NBFE = NG3(I3)
       DO 30 IFE=1,NBFE
        I3 = I3 + 1
        PF = ABS( NG3(I3) )
        NF = ABS( NG4(PF) )
C     LA FACE EST TELLE QUADRANGULAIRE
        IF( ABS( NG4(PF+1) )  .EQ.4) THEN
          IF(NA(1,NF).EQ.NBE1) THEN
            NA(1, M(NF) ) = IE
          ELSE
            NA(2, M(NF) ) = IE
          END IF
        END IF
   30  CONTINUE
       I3 = I3 + 1
   40 CONTINUE
      END
