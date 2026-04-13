      program gendoc
      external longg,last
      integer longg,last
      external kinfo
      character*80 kinfo

c     genere une documentation a partir des fichiers de help:
c            action.help      yg.help
c     et des grammaires:
c           action.grammaire  yg.grammaire
c      utilisation:

c gendoc | pr -w120 -l100  -h ".................... MANUELS DE PPYG ......................" |lpr -i14 -Php
      integer mxtxt        ! nombre maxi de lignes
      parameter(mxtxt=10000)
      integer mxkey       ! nombre maxi de cles
      parameter(mxkey=1024)        
      integer mxtas
      parameter(mxtas=1024)
      integer mxhcod
      parameter(mxhcod=256)
      integer nbexpl  ! nombre d'exemples, annexes, includes
      parameter(nbexpl=12)

      character*256 txt(mxtxt)
      character*64  key(mxkey)
      integer       deb(mxkey),nbl(mxkey)
      integer crit(mxkey),link(mxkey)
      integer nbkey,nbligne
      character*256 tas(mxtas)
      integer tag(mxkey)
      integer hcod(mxhcod)



      integer i,j,k,l,etiq
      character*64 namfil(2)    ! 2 grammaires
      integer lnamfil(2)
      character*80 date,heure,me
      integer ldate,lheure,lme
      character*256 buf
      character*64 annexes(nbexpl)    ! 12 annexes
      character*64 exemples(nbexpl)    ! 12 exemples
      character*64 includes(2,nbexpl)  ! 2 includes par exemple
      integer new_page
      parameter(new_page=12)

      do i=1,2
        namfil(i)=' '
      enddo
      do i=1,nbexpl
        annexes(i)=' '
        exemples(i)  =' '
        includes(1,i)=' '
        includes(2,i)=' '
      enddo
           
      etiq=10
      date=kinfo('DATE')
      date(7:8)=date(5:6)
      date(6:6)='/'
      date(4:5)=date(3:4)
      date(3:3)='/'
      ldate=longg(date)
      heure=kinfo('HEURE')
      heure(10:)=' '
      heure(9:9)='s'
      heure(7:8)=heure(5:6)
      heure(6:6)='m'
      heure(4:5)=heure(3:4)
      heure(3:3)='h'
      lheure=longg(heure)
          

      call getenvc('me'//char(0), me, len(me), lme)
      if(lme.le.0)then
        call getenvc('ME'//char(0), me, len(me), lme)
        if(lme.le.0)then
          print*,'ERROR, VOUS N''AVEZ PAS LE CONTEXTE DE MODULEF!!!'
          print*,'EN PARTICULIER NI "ME" NI "me" N''EST DEFINIE'
          stop  'GENDOC: Variable modulef non definie'
        endif
      endif


      namfil(1)='action'     ! grammaire 'action'
      lnamfil(1)=longg(namfil(1))
      namfil(2)='yg'         ! grammaire 'yg'
      lnamfil(2)=longg(namfil(2))

      annexes(1)='annexe1_doc'
      annexes(2)='annexe2_doc'
      annexes(3)='annexe3_doc'
      annexes(4)='annexe4_doc'
      annexes(5)='annexe5_doc'
      annexes(6)='annexe6_doc'
      annexes(7)='annexe7_doc'
      annexes(8)='annexe8_doc'
      annexes(9)='annexe9_doc'
      annexes(10)='annexe10_doc'
      annexes(11)='annexe11_doc'
               
      i=0
      i=i+1
      exemples(i)  ='YG.rc'
      includes(1,i)=' '
      includes(2,i)=' '

      i=i+1
      exemples(i)  ='../result.fv'
      includes(1,i)=' '
      includes(2,i)=' '
                  
      i=i+1
      exemples(i)  ='demo.fv'
      includes(1,i)='filtre.fv'
      includes(2,i)=' '

      i=i+1
      exemples(i)  ='briere.fv'
      includes(1,i)=' '
      includes(2,i)=' '

      i=i+1
      exemples(i)  ='ppinvmat.fv'
      includes(1,i)='invmat.ins'
      includes(2,i)='invmat.fv'
      
      do j=i+1,nbexpl
        exemples(j)  =' '
        includes(1,j)=' '
        includes(2,j)=' '
      enddo

      do k=1,2    ! pour touts les fichiers
       if(lnamfil(k).gt.0)then
        do i=1,40
          print*,' '
        enddo
        print*,'                               '
     +        ,'######################################################'
        print*,'                               '
     +        ,'############# MANUEL D''UTILISATION DE: ###############'
        print*,'                               '
     +        ,'#############         '
     +        ,namfil(k)(1:16),' ###############'
        print*,'                               '
     +        ,'#############    '
     +        ,'  ( ',date(1:ldate),' )        ','###############'
        print*,'                               '
     +        ,'#############    '
     +        ,'  ( ',heure(1:lheure),' )       ','###############'
        print*,'                               '
     +        ,'######################################################'
        write(*,*)char(new_page)
        nbkey=0
        nbligne=0
c       lecture des help
        open(etiq,
     +  file=me(1:lme)//'/ppad/'//namfil(k)(1:lnamfil(k))//'.help')
        call lire_help(etiq,txt,key,deb,nbl,crit,link,nbkey,nbligne
     +           ,mxkey,mxtxt)
        close(etiq)

c       lecture des grammaires
        open(etiq,
     +  file=me(1:lme)//'/gram/'//namfil(k)(1:lnamfil(k))//'.grammaire')
        call lire_gram(etiq,txt,key,deb,nbl,link,nbkey,nbligne
     +                ,mxkey,mxtxt,tas,tag,mxtas,hcod,mxhcod)
        close(etiq)
        write(*,*)char(new_page)
        write(*,*)char(new_page)
       endif
      enddo

      do i=1,40
        print*,' '
      enddo
      print*,'                               '
     +      ,'######################################################'
      print*,'                               '
     +      ,'###################### ANNEXES #######################'
      print*,'                               '
     +      ,'######################################################'
      do i=1,nbexpl    ! les 12 annexes
        if(last(annexes(i)).gt.0)then
          write(*,*)char(new_page)
          print*,' '
          print*,'                                        ANNEXE ',i
          print*,' '
          print*,' '
          print*,' '
          print*,' '
          print*,' '
          open(etiq,
     +    file=me(1:lme)//'/ppad/'//annexes(i)(1:last(annexes(i))))
3         continue
          read(etiq,'(a)',end=997)buf
          print*,buf(1:max(1,last(buf)))
          goto 3
997       continue
          close(etiq)
        endif     
      enddo    

      write(*,*)char(new_page)
      write(*,*)char(new_page)
      do i=1,40
        print*,' '
      enddo
      print*,'                               '
     +      ,'######################################################'
      print*,'                               '
     +      ,'##################### EXEMPLES #######################'
      print*,'                               '
     +      ,'######################################################'
      do i=1,nbexpl  ! les 12 exemples
        if(last(exemples(i)).gt.0)then
          write(*,*)char(new_page)
          print*,' '
          print*,'                                        EXEMPLE ',i
          print*,' '
          print*,' '
          print*,' '
          print*,' '
          print*,' '
          open(etiq,
     +    file=me(1:lme)//'/tesd/'//exemples(i)(1:last(exemples(i))))
1         continue
          read(etiq,'(a)',end=999)buf
          print*,buf(1:max(1,last(buf)))
          goto 1
999       continue
          close(etiq)
          do k=1,2 ! les 2 includes eventuels de l'exemple
            if(last(includes(k,i)).ne.0)then
              print*,' '
              print*,' '
              print*,'                                '
     +              ,' FICHIER D''INCLUDE NUMERO',k
              print*,' '
              open(etiq,file=
     +        me(1:lme)//'/tesd/'//includes(k,i)(1:last(includes(k,i))))
  2           continue
              read(etiq,'(a)',end=998)buf
              print*,buf(1:max(1,last(buf)))
              goto 2
  998         continue
              close(etiq)
            endif
          enddo
        endif
      enddo

      write(*,*)char(new_page)
      do i=1,40
        print*,' '
      enddo
      print*,'                               '
     +      ,'######################################################'
      print*,'                               '
     +      ,'################# FIN DU MANUEL  #####################'
      print*,'                               '
     +      ,'############# MERCI DE VOTRE ATTENTION ###############'
      print*,'                               '
     +      ,'######################################################'
      end
c==============================================================================
c      integer function get(c,key,link,mxkey,hcod,mxhcod)
c      character*(*) c
c      integer mxkey,mxhcod
c      character*64  key(mxkey)
c      integer link(mxkey)
c      integer hcod(mxhcod)
c
c      external longg,fhcod
c      integer longg,fhcod
c                
c      integer j,k,l,lc
c
c      lc=longg(c)       
c      k=fhcod(c(1:lc),mxhcod)
c      j=link(k)
c      do while(j.ne.0)
c        l=longg(key(j))         
c        if(c(1:lc).eq.key(j)(1:l))then
c          get=j
c          return
c        endif
c        j=link(j)
c      enddo
c      end
cc==============================================================================
c      subroutine inihcod(key,nbkey,mxkey,link,hcod,mxhcod)
c      integer mxkey,mxhcod
c      character*64  key(mxkey)
c      integer link(mxkey)
c      integer hcod(mxhcod)
c      integer nbkey
c         
c      external longg,fhcod
c      integer longg,fhcod
c              
c      integer i,k,l
c
c      do i=1,mxhcod
c        hcod(i)=0
c      enddo
c      do i=1,nbkey
c        link(i)=0
c      enddo
c      do i=1,nbkey     ! met les key dans link du hcod
c         l=longg(key(i))
c         k=fhcod(key(i)(1:l),mxhcod)
c         link(i)=hcod(k)
c         hcod(k)=i
c      enddo
c      end
cc==============================================================================
c      integer function fhcod(c,mxhcod)
c      character*(*) c
c      integer mxhcod
c      
c      integer i,l
c
c      l=len(c)
c      do i=1,len(c)
c        l=l+ichar(c(i:i))-ichar(' ')
c      enddo
c      fhcod=mod(l,mxhcod)+1
c      end
c==============================================================================
      subroutine lire_gram(etiq,txt,key,deb,nbl,link,nbkey,nbligne
     +     ,mxkey,mxtxt,tas,tag,mxtas,hcod,mxhcod)
      integer etiq,mxkey,mxtxt,mxhcod
      character*256 txt(mxtxt)
      character*64  key(mxkey)
      integer       deb(mxkey),nbl(mxkey),link(mxkey)
      integer nbkey,nbligne
      integer mxtas
      character*256 tas(mxtas)
      integer tag(mxkey)
      integer hcod(mxhcod)
   

      external longg,last
      integer longg,last
      character*256 buf
      integer i,j,jj,kk,k,l,ll,lc,d,ic
      logical keep,instruc,explic
      integer ptas,base,debtas
      character*1 trait(131)
      character*1 ligne_blanche
      character*31 predicats(3)
      character*1  spec(2)
      character*1 cro(2,2)
      character*12 conv(5)
      integer lconv(5)

      data trait/131*'_'/
      data ligne_blanche/' '/
      data predicats/'<if_funct>','<test_id>','<if_parameter>'/
      data spec/'$','#'/
      data cro/'[',']','{','}'/
      data conv/'conv_int'
     +         ,'conv_real'
     +         ,'conv_double'
     +         ,'conv_chaine'
     +         ,'conv_bool'/
      data lconv/8,9,11,11,9/

      base=0
      do i=1,mxkey
        tag(i)=base  ! pour imprimer une seule fois les keys
      enddo
      ptas=0
      debtas=1
      instruc=.true.
1     continue
      read(etiq,'(a)',end=999)buf
      keep=.true.
      do l=1,2         ! suprime les speciaux
        do while(index(buf,spec(l)).ne.0)
          k=index(buf,spec(l))
          buf(k:k)=' '
        enddo
      enddo
c     suprime les crochets   l=1 --> [,  l=2 --> ]
c     mais  garde les convertions entre []
      d=1
      do l=1,2   ! l=1 []     l=2 {}       
        do while(index(buf(d:),cro(1,l)).ne.0)
          i=index(buf(d:),cro(1,l))    !        [ {
          j=index(buf(d+i-1:),cro(2,l))    !     ] }
          do kk=1,5
            ic=index(buf(d+i-1:),conv(kk)(1:lconv(kk)))
            if(ic.ne.0.and.ic.lt.j)goto 11
          enddo
c         ici pas de convertions, on suprime
          j=index(buf(d+i-1:),cro(2,l))    !     ] }
          if(j.le.0)goto 5   ! pas de fermeture
          k=d+i+j-2
          do ll=k+1,256 
            buf(ll-j:ll-j)=buf(ll:ll)
            buf(ll:ll)=' '
          enddo
          d=min(k-j+1,256)
          goto 12
c         ici convertion ,on garde la convertion
11        continue
c         comprime la convertion vers [ 
          k=d+i-1
          do ll=k+1,256-ic+2
            buf(ll:ll)=buf(ll+ic-2:ll+ic-2)
            buf(ll+ic-2:ll+ic-2)=' '
          enddo
          j=index(buf(d+i-1:),cro(2,l))    !  ] }
          if(j.le.0)goto 5    ! pas de fermeture
          k=d+i+lconv(kk)-1
          ll=k+1
          do kk=0,256-(d+i+j-2)-1
            buf(ll+kk:ll+kk)=buf(d+i+j-2+kk:d+i+j-2+kk)
            if(d+i+j-2+kk.gt.ll+kk)then
              buf(d+i+j-2+kk:d+i+j-2+kk)=' '
            endif
          enddo
          d=min(ll+1,256)
12        continue
        enddo
5       continue
      enddo
      do l=1,3           ! suprime les predicats
        do while(index(buf,predicats(l)(1:last(predicats(l)))).ne.0)
          i=index(buf,predicats(l)(1:last(predicats(l))))
          j=i+last(predicats(l))-1
          k=j-i+1
          do ll=j+1,256      ! suprime les <test_id> de la grammaire
            buf(ll-k:ll-k)=buf(ll:ll)
            buf(ll:ll)=' '
          enddo
        enddo
      enddo
c     suprime les patterns ( | )
      d=1
      do while(index(buf(d:),'(').ne.0)
        i=index(buf(d:),'(')
        j=index(buf(d+i-1:),'|')
        k=index(buf(d+i+j-2:),')')
        if(j.le.0.or.k.le.0)goto 7    ! exit du do while
        j=i+j-1
        k=j+k-1
        do l=i+1,j-1
          if(buf(d+l-1:d+l-1).ne.' ')then
            i=d+i-1
            goto 6   ! next du do while
          endif
        enddo  
        do l=j+1,k-1
          if(buf(d+l-1:d+l-1).ne.' ')then
            i=d+i-1
            goto 6   ! next du do while
          endif
        enddo  
        i=d+i-1
        j=d+k-1
        k=j-i+1
        do l=j+1,256      ! suprime les ( | ) de la grammaire
          buf(l-k:l-k)=buf(l:l)
          buf(l:l)=' '
        enddo
6       continue      
        d=min(i+1,256)
      enddo
7     continue

c     remplace les patterns  | )   par   | ")
      d=1
      do while(index(buf(d:),'|').ne.0)
        j=index(buf(d:),'|')
        k=index(buf(d+j-1:),')')
        if(k.le.2)goto 17  ! exit du do while
        do l=j+1,j+k-2
          if(buf(d+l-1:d+l-1).ne.' ')then
            goto 16   ! next du do while
          endif
        enddo  
        buf(d+j:d+j)='"'
16      continue      
        d=min(d+j,256)
      enddo
17    continue

      if(index(buf,'[=]').ne.0)then
        goto 999
      elseif(index(buf,'{!').ne.0)then
        goto 999
      elseif(index(buf,'{@').ne.0)then
        goto 999
      elseif(index(buf,'<>').ne.0)then
        goto 999
      elseif(index(buf,'''=''').ne.0)then
        keep=.true.
      elseif(index(buf,'<=').ne.0)then
        keep=.false.
      elseif(index(buf,'<').ne.0)then
        keep=.true.
      elseif(index(buf,'=').ne.0)then
        keep=.false.
c      elseif(index(buf,'{').ne.0)then
c        keep=.false.
      elseif(index(buf,'%INCLUDE').ne.0)then
        keep=.false.
      endif
      if(keep)then
        l=max(last(buf),1)
        ptas=ptas+1
        tas(ptas)(1:)=' '
        tas(ptas)(2:)=buf
        if(instruc)then
          instruc=.false.
          print*,ligne_blanche
          print*,trait
          print*,ligne_blanche
          print*,' SYNTAXE DE L''INSTRUCTION:'
          print*,' ------------------------'
        endif
c        print*,ptas,' gram:',tas(ptas)(1:l)
        do ll=debtas,ptas
          l=max(last(tas(ll)),1)
          print*,tas(ll)(1:l)
        enddo
        debtas=ptas+1
      endif
      if(keep .and.index(buf,''';''').eq.0 .and.index(buf,';').ne.0)then
        base=base+1
        explic=.true.
          do i=1,ptas     ! on scan les regles de grammaire
            l=last(tas(i))
            if(l.gt.0)then
              do jj=nbkey,1,-1    ! on recherche une key dans la regle
                j=link(jj)
                d=1
                lc=last(key(j))
3               continue
                k=index(tas(i)(d:l),key(j)(1:lc))
                if(k.gt.1)then
                  if(key(j)(1:1).ne.''''.and.key(j)(1:1).ne.'<'
     +                             .and.tas(i)(d-1+k-1:d-1+k-1).eq.' '
     +                             .and.tas(i)(d-1+k+lc:d-1+k+lc).eq.' '
     +           .or.key(j)(1:1).eq.''''.or.key(j)(1:1).eq.'<' )then
                    if(tas(i)(d-1+k-1:d-1+k+lc).ne.' ; ')then
                      if(tag(j).lt.base)then ! si 1ere fois
                        if(key(j)(1:1).eq.'<')then ! si key de non terminal
                          tag(j)=2**30  ! une seule fois pour la grammaire
                        else       ! key ordinaire une fois par instruction
                          tag(j)=base
                        endif
                        keep=.false.
                        call printkey(j,txt,key,deb,nbl,nbkey,nbligne
     +                  ,mxkey,mxtxt,explic)
                        instruc=instruc .or. .not.explic
                      endif
                    endif
                  else
                    d=min(d+k+lc-1,l)    ! meme key sur la carte
                    goto 3
                  endif
                endif
              enddo  ! fin boucle sur les keys
            endif
          enddo   ! fin boucle sur le tas des regles 
        if(.not.keep)then
          ptas=0
          debtas=1
        endif
      endif
      goto 1
999   continue
      do i=1,mxkey
        if(tag(i).eq.0)then
          if(nbl(i).gt.0)then
            print*,'KEY inutilisee: "'
     +            ,key(i)(1:last(key(i))),'"'
          endif
        endif
      enddo
      end
c==============================================================================
      integer function last(c)
      character*(*) c
       
      integer i
      do i=len(c),1,-1
        if(c(i:i).ne.' ')then
          last=i
          return
        endif
      enddo
      last=0
      end
c==============================================================================
      subroutine lire_help(etiq,txt,key,deb,nbl,crit,link,nbkey,nbligne
     +     ,mxkey,mxtxt)
      integer etiq,mxkey,mxtxt
      character*256 txt(mxtxt)
      character*64  key(mxkey)
      integer       deb(mxkey),nbl(mxkey)
      integer crit(mxkey),link(mxkey)
      integer nbkey,nbligne

      external longg,last
      integer longg,last
      character*256 buf
      integer i,j,k,l,icod


      icod=-999
1     continue
      read(etiq,'(i4,a)',end=999)i,buf
      if(i.eq.-2)then ! fin cles
        icod=-999
      elseif(i.eq.icod)then ! carte de continuation  : texte
        if(index(buf,'Pas de HELP pour').eq.0)then
          nbl(nbkey)=nbl(nbkey)+1   ! une ligne de plus pour la key
          nbligne=nbligne+1
          txt(nbligne)=buf
c        else
c          print*,'Pas de HELP pour "',key(nbkey)(1:last(key(nbkey))),'"'
        endif
      else ! debut code
        l=longg(buf)
        buf(l+1:)=' '
        if(buf(1:1).eq.'"')buf(1:1)=' '
        if(buf(l:l).eq.'"')buf(l:)=' '
        l=longg(buf)
        icod=i
        nbkey=nbkey+1          ! nouvelle key
        key(nbkey)=buf(1:l)    ! copie le key
        deb(nbkey)=nbligne+1   ! debut key
        nbl(nbkey)=0           ! nombre de lignes de la key
      endif
      goto 1
999   continue ! fin de la lecture
c     tri des cles par taille croissante
      do i=1,nbkey
        buf=key(i)
        crit(i)=longg(buf)
        link(i)=i
      enddo
      call heapi2(crit,link,nbkey)

c      print*,' nombre de cles:',nbkey
c      print*,' nombre de lignes de texte:',nbligne
c      do i=1,nbkey
c        call printkey(link(i),txt,key,deb,nbl,nbkey,nbligne
c     +     ,mxkey,mxtxt,.false.)
c      enddo
      end
c=============================================================
      subroutine printkey(nu,txt,key,deb,nbl,nbkey,nbligne
     +     ,mxkey,mxtxt,explic)
      integer nu,mxkey,mxtxt
      logical explic
      character*256 txt(mxtxt)
      character*64  key(mxkey)
      integer       deb(mxkey),nbl(mxkey)
      integer nbkey,nbligne
         
      external last
      integer  last
      integer j,l
       
      if(nbl(nu).gt.0)then
        if(explic)then
          explic=.false.
          print*,' EXPLICATIONS:'
          print*,' ------------'
        endif
        l=last(key(nu))
        print*,'---->',key(nu)(1:l)
        do j=1,nbl(nu)
           l=last(txt(deb(nu)+j-1))
           if(l.gt.0)then
             print*,'          ',txt(deb(nu)+j-1)(1:l)
           endif
        enddo
      endif
      end

