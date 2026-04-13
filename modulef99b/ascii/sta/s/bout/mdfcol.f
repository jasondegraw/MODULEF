      subroutine mdfcol(nfic,namfic)
      integer nfic
      character*(*) namfic
c     initialise   tcbut pour modulef
c     lit un fichier asci de descrition de la table des couleurs des menus
c     description par nom des couleurs
c     on a droit a :
c      teinte     :  rouge vert bleu jaune cyan magenta orange  blanc noir brun beige
c      saturation :  pale    dense
c      intensite  :  sombre  clair
c      adverbe    :  tres    peu
c     <couleur>:=*(*<adverbe> <teinte> *( *<adverbe> (<saturation> |<intensitee>)))
       include 'boutons.ins'
       include 'external_boutons.ins'
      external scan99
      character*16 scan99
C ======================================================================
      integer maxi
      parameter(maxi=8)
      integer mxhue,mxsat,mxite,mxadv
      parameter(mxhue=12,mxsat=2,mxite=2,mxadv=2)
      integer i,j,k,status,ncarte,lbuff
      real h(maxi),s(maxi),l(maxi),r,v,b,rr,vv,bb,d,si
      character*64 token
      character*256 buff,buf
      character*64 couleur(4) ! couleurs lues 
      character*8  teinte(mxhue),satur(mxsat),intens(mxite),adv(mxadv)
      real huet(mxhue),satt (mxhue),intet(mxhue)  
      real csat(mxsat)
      real cinte(mxite)
      real cadv(mxadv)
c     jsatur=nombre d'adjectifs de saturation
c     jintens=nombre d'adjectifs d'intensitee
c     ka= nombre d'adverbes
c     ki= nombre d'adverbes pour les intensitees
c     ks= nombre d'adverbes pour les saturations
c     kt= nombre d'adverbes pour une teinte
c     nbt= nombre de teintes pour une couleur
c     indx=index dans la chaine de caractere a analyser
      integer ki,ks,ka,kt(maxi),jsatur,jintens,indx,nbt
c     tableaux des adverbes (saturation,itensitee,teinte)
      integer jadvsat(maxi),jadvite(maxi),jadvhue(maxi,maxi)
      integer jadv(maxi)

      data teinte/
     +            'vert ' ,'bleu' ,'rouge','cyan','magenta' ,'jaune'    #FR
     +           ,'orange','blanc','noir' ,'brun','beige' ,'gris'/      #FR
C    +            'green' ,'blue' ,'red  ','cyan','magenta' ,'yellow'   #GB
C    +           ,'orange','white','black' ,'brown' ,'beige' ,'gray'/   #GB
      data huet/0.333333333,0.66666,0.    ,0.5      ,0.83333 ,0.166666
     +          ,0.08333  ,0.     ,0.     ,0.051666 ,0.045833,0./
      data satt/1.        ,1.     ,1.     ,1.       ,1.      ,1.
     +          ,1.       ,1.     ,0.     ,1.       ,.6      ,0./
      data intet/1.       ,1.     ,1.     ,1.       ,1.      ,1.
     +          ,1.       ,1.     ,0.     ,.5       ,.8      ,.5 /
      data satur/'pale','dense'/
      data csat/  .5 ,  1.2/
      data intens/
     +     'sombre','clair'/                                            #FR
C    +     'dark','light'/                                              #GB
      data cinte/   .6   , 1.45/
      data adv 
     +       /'tres','peu'/                                             #FR
C    +       /'much','few'/                                             #GB
      data cadv  / 1.3  ,0.7/




          
      call wchars('MDFCOL: LECTURE DES COULEURS DES BOUTONS')           #FR
C     call wchars('MDFCOL: READ COLOR BUTONS')                          #GB
      open(nfic,file=namfic(1:len(namfic)),form='FORMATTED',status='OLD'
     +        ,iostat=status)
      if(status.ne.0)then
        buff=namfic
        lbuff=len(namfic)
        call wchari(STATUS,
     +         'MDFCOL:ERREUR A L''OUVERTURE DE "'                      #FR
C    +         'MDFCOL:ERROR WHILE OPENING FILE "'                      #GB
     +        //buff(1:lbuff)//'"')
        call dring
        return
      endif
       
      nbcoul=0
1     continue
      nbcoul=nbcoul+1
      read(nfic,*,err=999,end=888)ncarte,couleur
c      print*,nbcoul,' : couleur: '
c     +  ,('"'//couleur(i)(1:longg(couleur(i)))//'" ',i=1,4)
c     analyse des couleurs
      do i=1,4 ! pour les 4 couleur de lues
        indx=1
        nbt=0 ! nombre de teintes
        ka=0  ! nombre d'adverbes
        jintens=0
        jsatur=0
        token=scan99(indx,couleur(i)(1:longg(couleur(i))) )

200     continue
c        print*,'token="',token(1:longg(token))
c       ADVERBE
        if(longg(token).ne.0)then  
c          print*,'token="',token(1:longg(token)),'"'
          do j=1,mxadv
            if(token(1:longg(token)).eq.adv(j)(1:longg(adv(j))))then
               ka=ka+1
               jadv(ka)=j
               token=scan99(indx,couleur(i)(1:longg(couleur(i))) )
               goto 200  ! repetition adverbe de teinte 
            endif
          enddo
        endif
c       TEINTE
        if(longg(token).ne.0)then
          do j=1,mxhue
            if(token(1:longg(token)).eq.teinte(j)(1:longg(teinte(j))))
     +      then
              nbt=nbt+1
              h(nbt)=huet(j)
              s(nbt)=satt(j)
              l(nbt)=intet(j)
              kt(nbt)=ka ! nombre d'adverbes pour la teinte
              do k=1,ka
                jadvhue(k,nbt)=jadv(k)  ! adverbes de la teinte 
              enddo
              ka=0
              token=scan99(indx,couleur(i)(1:longg(couleur(i))) )
              goto 100
            endif
          enddo
        endif
        goto 555 ! interpretation finale ( combinaison des couleurs ) 

100     continue
c       ADVERBE
        if(longg(token).ne.0)then  
c          print*,'token="',token(1:longg(token)),'"'
          do j=1,mxadv
            if(token(1:longg(token)).eq.adv(j)(1:longg(adv(j))))then
               ka=ka+1
               jadv(ka)=j
               token=scan99(indx,couleur(i)(1:longg(couleur(i))) )
               goto 100  ! repetition adverbe, adjectif
            endif
          enddo
        endif
c       SATURATION
        if(longg(token).ne.0)then  
c          print*,'token="',token(1:longg(token)),'"'
          jsatur=0
          do j=1,mxsat
            if(token(1:longg(token)).eq.satur(j)(1:longg(satur(j))))
     +      then
               jsatur=j
               do ks=1,ka
                 jadvsat(ks)=jadv(ks)
               enddo
               ks=ka
               ka=0
               token=scan99(indx,couleur(i)(1:longg(couleur(i))) )
               goto 100    ! repetition adverbe,adjectif
            endif
          enddo
        endif
c       INTENSITE 
        if(longg(token).ne.0)then  
          jintens=0
          do j=1,mxite
            if(token(1:longg(token)).eq.intens(j)(1:longg(intens(j))))
     +      then
               jintens=j
               do ki=1,ka
                 jadvite(ki)=jadv(ka)
               enddo
               ki=ka
               ka=0
               token=scan99(indx,couleur(i)(1:longg(couleur(i))) )
               goto 100  ! repetition adverbe, adjectif 
            endif
          enddo
        endif 
c       interpretation des resultats compiles  ( pour une teinte 
        if(jintens.ne.0)then
          d=(cinte(jintens)-1.)      ! sombre | clair 
          si=sign(1.,d)
          d=abs(d)
          do j=1,ki ! adverbe pour les intensitees 
            if(jadvite(j).ne.0)then
              d=d*cadv(jadvite(j))   ! tres  | peu
            endif
          enddo
          l(nbt)=l(nbt)*(1.+si*d)
          if(l(nbt).gt.1.)then
            s(nbt)=s(nbt)-(l(nbt)-1.)
          endif
          s(nbt)=min(max(s(nbt),0.),1.)
          l(nbt)=min(max(l(nbt),0.),1.)
          jintens=0
        endif
        if(jsatur.ne.0)then
          d=(csat(jsatur)-1.)        ! pale |  dense 
          si=sign(1.,d)
          d=abs(d)
          do j=1,ks ! adverbe pour les saturations 
            if(jadvsat(j).ne.0)then
              d=d*cadv(jadvsat(j))   ! tres | peu 
            endif
          enddo
          s(nbt)=s(nbt)*(1.+si*d)
          if(s(nbt).gt.1)then
            l(nbt)=l(nbt)+(s(nbt)-1.)
          endif
          s(nbt)=min(max(s(nbt),0.),1.)
          l(nbt)=min(max(l(nbt),0.),1.)
          jsatur=0
        endif 
        goto 200      ! repetition de teintes 

555     continue
c       ! combinaison des couleurs 
        r=0.
        v=0.
        b=0.
c        sd=0.
        do j=1,nbt
          d=1.
          do k=1,kt(j)   ! traitement des adverbes de la teinte
            d=d*cadv(jadvhue(k,j))
          enddo
c          sd=sd+d
          call hsvrgb(h(j),s(j),l(j),rr,vv,bb)
          r=r+rr*d
          v=v+vv*d
          b=b+bb*d
c          print*,'couleur partiel:hsv=',h(j),s(j),l(j),' rvb=',rr,vv,bb
c          print*,'                ponderation sur rvb:',d
c          print*,'                nombre d''adverbes de teinte:',kt(j)
        enddo
c        r=r/sd
c        v=v/sd
c        b=b/sd
c       normalisation des couleurs
        d=max(r,v,b)
        if(d.gt.1.)then
          r=r/d
          v=v/d
          b=b/d
        endif
        call setcol(r,v,b)
        rvb(1,i,nbcoul)=r
        rvb(2,i,nbcoul)=v
        rvb(3,i,nbcoul)=b
        call inqnco(tcbut(i,nbcoul))
c        print*,'COULEUR FINALE: rvb=',r,v,b
c     +       ,' numero couleur=',tcbut(i,nbcoul)
      enddo
      if(nbcoul.lt.maxcol)then
        goto 1
      else 
        goto 888
      endif

999   continue ! erreure de lecture
      buf=namfic
      lbuff=len(namfic)
      write(buff,'(a,i5)')
     +      ' MDFCOL: ERREUR DE LECTURE DANS "'                         #FR
C    +      ' MDFCOL: ERROR WHILE READING FILE "'                       #GB
     +      //buf(1:lbuff)
     +      //'" A LA LIGNE:'                                           #FR
C    +      //'" AT LINE:'                                              #GB
     +      ,nbcoul
      call wchars(BUFF)
      call dring

888   continue ! end of file
      close(nfic)
      call wchars(
     +     'MDFCOL: FIN DE LA LECTURE DES COULEURS DES BOUTONS')        #FR
C    +     'MDFCOL: END OF COLOR BUTTONS READ')                         #GB
c      do j=1,nbcoul
c        print*,j,' : tcbut=',(tcbut(i,j),i=1,4)
c        print*,j,' : rvb=',((rvb(k,i,j),k=1,3),i=1,4)
c      enddo
      end
