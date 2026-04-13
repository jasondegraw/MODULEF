      SUBROUTINE IMTA01(M,NTAB0,NTAB1,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  UTILITAIRE IMTA01 : IMPRIMER LES 2 PREMIERS TABLEAUX D UNE S.D. ET
C  -----------------   TABLEAUX ASSOCIES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  --------------------
C  M     : SUPER-TABLEAU
C  NTAB0 : PREMIER TABLEAU DE LA S.D
C  NTAB1 : DEUXIEME TABLEAU DE LA S.D
C  IMPR  : PARAMETRE D IMPRESSION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),NTAB0(32),NTAB1(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C
C     IMPRESSION DU PREMIER TABLEAU
C     -----------------------------
      IMPR1 = IABS(IMPR)
      WRITE (IMPRIM,100) NTAB0(29),NTAB0(30),NTAB0
      NTA   = NTAB0(32)
      IF( NTA .LE. 0  .OR. IMPR1 .LT. 3) RETURN
      IF(( IMPR1 .GT. 7) .AND. (IMPR1 .LT. 10)) RETURN
C
C     IMPRESSION DU DEUXIEME TABLEAU ET DES TABLEAUX ASSOCIES
C     -------------------------------------------------------
      CALL IMTASD(M,NTAB1,NTA,IMPR1)
C
C 100 FORMAT(1X,78('&')//5X,'PRINT OUT OF D.S. ',A4,' OF LEVEL',        #GB
C    +       I3//1X,78('&')/                                            #GB
C    +       ' TITLE                           : ',20A4/                #GB
C    +       ' DATE AND USER''S NAME            : ',2A4,2X,6A4/         #GB
C    +       ' DATA STRUCTURE TYPE             : ',A4/                  #GB
C    +       ' LEVEL AND STATE NUMBER          : ',2I6/                 #GB
C    +       ' NUMBER OF ASSOCIATED TABLES     : ',I6/)                 #GB
C
 100  FORMAT(1X,78('&')//5X,'IMPRESSION DE LA S.D. ',A4,' DE NIVEAU',   #F
     +       I3//1X,78('&')/                                            #F
     +       ' TITRE                           : ',20A4/                #F
     +       ' DATE ET NOM UTILISATEUR         : ',2A4,2X,6A4/          #F
     +       ' TYPE DE LA STRUCTURE DE DONNEES : ',A4/                  #F
     +       ' NIVEAU ET NUMERO D''ETAT         : ',2I6/                #F
     +       ' NOMBRE DE TABLEAUX ASSOCIES     : ',I6/)                 #F
C
      END
