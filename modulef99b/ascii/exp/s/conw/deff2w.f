      SUBROUTINE DEFF2W(NUCOU,NFDATA,SAVE,IBACK)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INTRODUCTION DU NOMBRE DE COUCHES (DEFFOW)
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE & SORTIE :
C     NUCOU :  VOIR DEFFOW
C     NFDATA : NUMERO D'UNITE LOGIQUE DU FICHIER DE SAUVEGARDE
C              SI = 0 --> PAS DE SAUVEGARDE
C     SAVE = .TRUE. SI IL FAUT SAUVER DANS LE DATA (NFDATA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.GOLGOLAB     INRIA  1988
C ......................................................................
      INTEGER NUCOU(3,*)
      LOGICAL SAVE
C
C
      IMPRIM = IINFO('I')
C
    1 IF (SAVE) WRITE(IMPRIM,100) NUCOU(1,1)
      CALL LIBENT(I)
      IF ( I .LT. NUCOU(1,1) ) THEN
         IF (SAVE) WRITE(IMPRIM,200)
         GO TO 1
      ENDIF
      IBACK = IBACK + 1
      IF ( SAVE ) WRITE(NFDATA,300) I     
      NUCOU(2,1) = I
C                = BORNE SUP DES SECTIONS
      NUCOU(3,1) = -1
C                = TYPE MATRICE
      NUCOU(1,2) = I 
C                = BORNE INF DE LA SECTION SUIVANTE   
C
C 100 FORMAT(' FROM SECTION ',I5,' TO WHICH SECTION     (I) SECTION ')  #GB
C 200 FORMAT(' %% ERROR DEFF2W : THE TOP SECTION MUST BE'               #GB
C    +,/,    '    SUPERIOR TO THE BOTTOM SECTION')                      #GB
C 300 FORMAT(I6,T51,'$ TOP SECTION')                                    #GB
C
  100 FORMAT(' DE LA SECTION ',I5,' A QUELLE SECTION     (I) SECTION ') #F
  200 FORMAT(' %% ERREUR DEFF2W : LA SECTION SUPERIEURE DOIT ETRE'      #F
     +,/,    '    SUPERIEURE A LA SECTION DE BASE')                     #F
  300 FORMAT(I6,T51,'$ SECTION SUPERIEUR')                              #F
C
      END
