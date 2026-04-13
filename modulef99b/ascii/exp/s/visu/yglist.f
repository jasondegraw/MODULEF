      subroutine yglist(nbname,name,refnam,siznam,typnam,adrgen,extern
     +    ,valid,descri,mem,rmem,dmem,sizmem,ivalnam,rvalnam,dvalnam
     +    ,gener,sizgen,fncara)
      integer sizmem
      include 'td2d_params.ins'
      include 'genere.ins'
c*****************************************************************
c     nbname :nombre d'identificateurs memorises
c     name :tableau des identificateurs
      character name(mxcara)*1
c     DESCRIPTION D'UN IDENTIFICATEUR.........................
c     refnam :pointe sur name (debut de l'identificateur)
c     siznam :nombre de caracteres de l'identificateur )
c     typnam :type de l'identificateur(label/typ/proc...) si <0 param formel
c                                                            ==================
c     adrgen = adresse d'implantation de l'identificateur en code genere
c     valid = si typnam=label  adresse du label
c             si typnam=reel   adresse du descripteur dans descri
c             si typnam=double adresse du descripteur dans descri
c             si typnam=entier adresse du descripteur dans descri
c             si typnam=chaine adresse du descripteur dans descri
c             si typnam=proc   adresse du descripteur dans descri
c             si typnam=fentier,...   adresse du descripteur dans descri
      integer refnam(mxname),siznam(mxname),nbname
      integer typnam(mxname),adrgen(mxname)
      integer valid(mxname)
      integer extern(mxname)
      integer fncara(mxname)
c     descripteur de tableau : nb-indices *(borne inf,borne sup)
c     descripteur de proc    : nb param
      integer descri(mxname*5)
      integer mem(sizmem)
      real rmem(sizmem)
      double precision dmem(sizmem/2)
c     tableaux des valeurs si l'identificateur est un parameter
      integer          ivalnam(mxname)
      real             rvalnam(mxname)
      double precision dvalnam(mxname)
c     si chaine ivalnam= nombre de caracteres      
c     si function ivalnam=adresse de la valeur de la fonction
c                  fncara= nombre de caracteres de la fonction
      integer sizgen
      integer gener(sizgen)
c******************************************************************
      external ygtype
      character*12 ygtype

      integer i,j,k,n,l
      character*8 ff(-1:1)
      data ff/'FORMEL','INCONNU','VARIABLE'/
             
      print*,'............... LISTE DES IDENTIFICATEURS ...............'#FR
c     print*,'...................  IDENTIFIERS LIST ...................'#GB
      do i=1,nbname
        print*,i,': nom="',(name(refnam(i)+k-1),k=1,siznam(i)),'"'
     +          ,' type= ',ygtype(1000*typnam(i)),' '
     +          ,ff(sign(1,typnam(i)))
     +          ,' adrgen=',adrgen(i)
     +          ,' valid=',valid(i)
        if(typnam(i).lt.0)then
c         variable formelle
          if(abs(typnam(i)).eq.chaine)then
            print*,'        nombre de caracteres:',ivalnam(i)
          endif
          if(abs(typnam(i)).eq.proc)then
            print*,'       SUBROUTINE FORMELLE CAS NON TRAITE'          #FR
c           print*,'       FORMAL SUBROUTINE NO TREATMENT'              #GB
          elseif(abs(typnam(i)).eq.fentier)then
            print*,'       INTEGER FUNCTION FORMELLE CAS NON TRAITE'    #FR
c           print*,'       FORMAL INTEGER FUNCTION NO TREATMENT'        #GB
          elseif(abs(typnam(i)).eq.freel)then                           
            print*,'       REAL FUNCTION FORMELLE CAS NON TRAITE'       #FR
c           print*,'       FORMAL REAL FUNCTION FORMELLE NO TREATMENT'  #GB
          elseif(abs(typnam(i)).eq.fdouble)then
            print*,'       DOUBLE PRECISION FUNCTION FORMELLE'          #FR
     +            ,' CAS NON TRAITE'                                    #FR
c           print*,'       FORMAL DOUBLE PRECISION FUNCTION'            #GB
C    +            ,' NO TREATMENT'                                      #GB
          elseif(abs(typnam(i)).eq.fbool)then
            print*,'       LOGICAL FUNCTION FORMELLE CAS NON TRAITE'    #FR
c           print*,'       FORMAL LOGICAL FUNCTION NO TREATMENT'        #GB
          elseif(abs(typnam(i)).eq.fdynamique)then
            print*,'       DYNAMIQUE FUNCTION FORMELLE CAS NON TRAITE'  #FR
c           print*,'       FORMAL DYNAMIQUE FUNCTION NO TREATMENT'      #GB
          elseif(abs(typnam(i)).eq.fchaine)then
            print*,'       CHARACTER FUNCTION FORMELLE CAS NON TRAITE'  #FR
c           print*,'       FORMAL CHARACTER FUNCTION NO TREATMENT'      #GB
          elseif(abs(typnam(i)).eq.label)then
            print*,'       adresse=',adrgen(i)
          else
            n=descri(valid(i))
            if(n.eq.0)then
              print*,'       SCALAIR en',adrgen(i)                      #FR
c             print*,'       SCALAR at',adrgen(i)                       #GB
            else
              print*,'       TABLEAU de',n/2,' indice(s) en'            #FR
c             print*,'       ARRAY of',n/2,' indice(s) at'              #GB
     +              ,adrgen(i)
            endif
            do j=1,n,2
              print*,'      ',j,' adresse borne inf=',descri(valid(i)+j)#FR
c             print*,'      ',j,' adress limit inf=',descri(valid(i)+j) #GB
     +                     ,' : adresse borne sup=',descri(valid(i)+j+1)#FR
c    +                     ,' : adress limit sup=',descri(valid(i)+j+1) #GB
            enddo
          endif
        else
c         variable normale
          if(typnam(i).eq.chaine)then
            print*,'   chaine: nombre de caracteres:',ivalnam(i)        #FR
c           print*,'   chaine: number of characters:',ivalnam(i)        #GB
            print*,'        dans la memoire:',mem(adrgen(i))            #FR
c           print*,'        in memory:',mem(adrgen(i))                  #GB
          endif
          if(    typnam(i).eq.proc
     +       .or.typnam(i).eq.fentier
     +       .or.typnam(i).eq.freel
     +       .or.typnam(i).eq.fbool
     +       .or.typnam(i).eq.fdouble
     +       .or.typnam(i).eq.fchaine
     +       .or.typnam(i).eq.fdynamique
     +    )then
            if(typnam(i).eq.fchaine)then
              print*,'   fchaine: nombre de caracteres:',fncara(i)      #FR
c             print*,'   fchaine: number of characters:',fncara(i)      #GB
              print*,'            dans la memoire:',mem(ivalnam(i))     #FR
c             print*,'            in memory:',mem(ivalnam(i))           #GB
            endif
            n=descri(valid(i))
            l=descri(valid(i)+1)
            print*,'        nombre de parametres=',n
            if(adrgen(i).le.vide)then
              print*,'        subroutine / function EXTERNAL'
              print*,'            apellee en:'                          #FR
c             print*,'            call at:'                             #GB
              j=adrgen(i)
100           continue
              if(j.lt.vide)then
                print*,'              yglist:    j=',j
                j=gener(abs(j))
                goto 100
              endif  
            endif
            if(l.gt.0)then
              do j=1,n
                print*,'       adresse parametre',n-j+1,' =',descri(l)  #FR
c               print*,'      parameter adress',n-j+1,' =',descri(l)    #GB
                l=descri(l+1)
              enddo
            else
              print*,'       procedure deja definie '                   #FR
c             print*,'       procedure still definmed '                 #GB
            endif
            if(typnam(i).ne.proc)then
              print*,'        adresse de la valeur de la function:'     #FR
c             print*,'        value adress of the function:'            #GB
     +              ,ivalnam(i)
            endif
          elseif(typnam(i).eq.label)then
            print*,'       adresse de l''adresse=',adrgen(i)            #FR
c           print*,'       adress of the adress=',adrgen(i)             #GB
          elseif(typnam(i).eq.pentier)then
            print*,'       valeur=',ivalnam(i)                          #FR
c           print*,'       value=',ivalnam(i)                           #GB
          elseif(typnam(i).eq.preel)then
            print*,'       valeur=',rvalnam(i)                          #FR
c           print*,'       value=',rvalnam(i)                           #GB
          elseif(typnam(i).eq.pdouble)then
            print*,'       valeur=',dvalnam(i)                          #FR
c           print*,'       value=',dvalnam(i)                           #GB
          elseif(typnam(i).eq.pbool)then
            print*,'       valeur=',ivalnam(i)                          #FR
c           print*,'       value=',ivalnam(i)                           #GB
          else
            if(extern(i).ne.0)then
              print*,'            EXTERNAL  ( appartient a un common)'  #FR
c             print*,'            EXTERNAL  ( in a common)'             #GB
            endif
            n=descri(valid(i))
            if(n.eq.0)then
              print*,'       SCALAIR en',adrgen(i)                      #FR
c             print*,'       SCALAR at',adrgen(i)                       #GB
            else
              print*,'       TABLEAU de',n/2,' indice(s) en'            #FR
c             print*,'       ARRAY of',n/2,' indice(s) at'              #GB
     +              ,adrgen(i)
            endif
            do j=1,n,2
              print*,'      ',j,' borne inf=',descri(valid(i)+j)        #FR
c             print*,'      ',j,' limit inf=',descri(valid(i)+j)        #GB
     +                         ,' : borne sup=',descri(valid(i)+j+1)    #FR
c    +                         ,' : limit sup=',descri(valid(i)+j+1)    #GB
            enddo
            if(typnam(i).eq.dynamique)then
              print*,'       Adresse dans mem:',mem(adrgen(i))          #FR
c             print*,'       Adress in mem:',mem(adrgen(i))             #GB
            endif
          endif
        endif
      enddo
      print*,'............FIN LISTE DES IDENTIFICATEURS ...............'#FR
c     print*,'................END INDENTIFIERS LISTE  .................'#GB
      end
