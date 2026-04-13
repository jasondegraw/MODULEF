      SUBROUTINE RETPAG(IUNIT,NUMENR,BUF,LPAGE,NBPAGE)
C***********************************************************************
C    BUT : SOUS PROGRAMME NON PORTABLE PERMETTANT DE BALAYER UN FICHIER
C    ------ EN ACCES DIRECT JUSQU'A LA FIN DU FICHIER
C           ATTENTION IL N'Y A AUCUNE VERIFICATION DU TYPE D'ERREUR
C***********************************************************************
C     MOTIVATION : SOUS UNIX LA FIN DE FICHIER EST REPERE PAR L'OPTION 
C     ------------ END = , ALORS QUE SOUS MULTICS LES OPTIONS  
C                  REC = , ET END = SONT INCOMPATIBLES . 
C***********************************************************************
C      EN ENTREE : 
C      -----------
C         IUNIT  : NUMERO D'ETIQUETTE LOGIQUE
C         NUMENR : NUMERO DE L'ENREGISTREMENT A LIRE
C             SI NUMENR EST < 0 ON BALAYE LE FICHIER POUR RETOURNER LE
C              NOMBRE DE PAGE DE CELUI CI SINON ON LIT L'ENREGISTREMENT
C              NUMRENG DANS LE BUFFER BUF      
C         LPAGE  : LONGUEUR DU TABLEAU BUF    
C      EN SORTIE :
C      -----------
C         BUF    : CONTENU DE L'ENREGISTREMENT SI NUMREN >0
C                VIDE SINON
C         NBPAGE : NOMBRE DE PAGE SI NUMREG <=0
C               VIDE SINON
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION BUF(LPAGE)  
      IF (NUMENR .GT. 0) THEN
C   
C      VERSION MULTICS
C
C        READ (IUNIT,REC=NUMENR,ERR=150) BUF
C   
C      VERSION UNIX
C
        READ (IUNIT,REC=NUMENR,ERR=150) BUF
  150   CONTINUE
      ELSE
C
C     VERSION MULTIX
C               
        NBPAGE = 1
  200   CONTINUE
        READ (IUNIT,REC=NBPAGE,ERR=250,IOSTAT=IO) BUF
C
C     VERSION UNIX
C               
C        READ (IUNIT,REC=NUMENR,ERR=150,END=250) 
        NBPAGE = NBPAGE + 1
        GOTO 200
  250   CONTINUE  
        NBPAGE = NBPAGE - 1
      ENDIF
      RETURN
      END
