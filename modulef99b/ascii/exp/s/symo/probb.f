      SUBROUTINE PROBB(PRNM,LPRNM,PREX,LPR,LEX,
     +NMBI,LNMBI,PRBI,LPRBI,BIBI,LBIBI2)
C RELATIONS DE BIBLIOTHEQUES A BIBLIOTHEQUES
C PREX : TABLEAU CREE PAR PRORES (VOIR CE SP)
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
      IMPLICIT INTEGER (A-Z)
      INTEGER PRNM(LPRNM),PREX(*),NMBI(LNMBI),
     +   PRBI(LPRBI),BIBI(LBIBI2,LBIBI2)
      CHARACTER*1 CHOIX
C
C LECTURE SYSTEMATIQUE DE 'BIBI', CAR PROBBT ET PROBBC LE MODIFIENT
  100 CALL CATXL('BIBI',BIBI,LBIBI2*LBIBI2,LBIBI,ICODE)
      IF (ICODE.NE.0) THEN
         CALL CATERR(ICODE)
         RETURN
      END IF
C
C CHOIX DE L'UTILISATEUR
  200 WRITE (*,1000)
      READ  (*,'(A)') CHOIX
      IF (CHOIX.EQ.' ') RETURN
C
      IF (CHOIX.EQ.'M') THEN
         CALL PROBBM(NMBI,LNMBI,BIBI,LBIBI2)
         GOTO 200
      ELSE IF (CHOIX.EQ.'T') THEN
         CALL PROBBT(NMBI,LNMBI,BIBI,LBIBI2)
         GOTO 100
      ELSE IF (CHOIX.EQ.'C') THEN
         CALL PROBBC(NMBI,LNMBI,BIBI,LBIBI2)
         GOTO 100
      ELSE IF (CHOIX.EQ.'P') THEN
         CALL PROBBP(PRNM,LPRNM,PREX,LPR,LEX,
     +   NMBI,LNMBI,PRBI,LPRBI)
         GOTO 200
      ELSE IF (CHOIX.EQ.'A') THEN
         CALL PROBBA(NMBI,LNMBI,BIBI,LBIBI2)
         GOTO 200
      ELSE
         WRITE (*,2000) CHOIX
         GOTO 200
      END IF
C
C1000 FORMAT (/' CHOOSE ONE OF THE FOLLOWING OPTIONS :'/                #GB
C    +   '    M          MATRIX OF THE LIBRARIES'/                      #GB
C    +   '    T          SORTING OF LIBRARIES'/                         #GB
C    +   '    C          CIRCUIT IN THE LIBRARIES'/                     #GB
C    +   '    P          PROCEDURES LINKING TWO LIBRARIES'/             #GB
C    +   '    A          MATRIX VALUE ASSIGNMENT'/                      #GB
C    +   '    (RETURN)   QUIT')                                         #GB
C2000 FORMAT(/' OPTION UNKNOWN : ',A)                                   #GB
C
 1000 FORMAT (/' CHOISISSEZ L''UNE DE CES OPTIONS :'/                   #F
     +   '    M          MATRICE DES BIBLIOTHEQUES'/                    #F
     +   '    T          TRI DES BIBLIOTHEQUES'/                        #F
     +   '    C          CIRCUITS DANS LES BIBLIOTHEQUES'/              #F
     +   '    P          PROCEDURES LIANT DEUX BIBLIOTHEQUES'/          #F
     +   '    A          AFFECTATION DE LA MATRICE'/                    #F
     +   '    (RETURN)   QUITTER')                                      #F
 2000 FORMAT(/' OPTION INCONNUE : ',A)                                  #F
C
      END
