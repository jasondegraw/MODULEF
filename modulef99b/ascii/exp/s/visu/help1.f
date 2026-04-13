      subroutine help1(string0)
      character*(*) string0
c     fait le help du bouton ptbut 
c    en in:
c      string = mot cle
      integer i
      include 'td2d.ins'
      external longg
      integer longg
c ======================================================================
      integer j,k,kk,l,icod,adrc,lstr
      character*256 buf
      character*256 buf1
      integer nfic2,status,hlp
      character*12 namhlp(2)
      logical find,find1,all
      include 'yg_mots_cles.ins'
      data namhlp/'action.help '
     +           ,'yg.help'/
      
      lstr=longg(string0)
      if(lstr.eq.0)then
        all=.true.
      else
        all=.false.
      endif
      if(.not.all)then
        do  i=1,nbcles
          adrc=adr(i)
          if(nbc(i).eq.lstr)then
            k=nbc(i)
            do  j=1,k
              l=adrc+j-1
              if(cles(l).ne.string0(j:j))then
                goto 9020
              endif
            enddo
            icod=val(i)
            goto 9030
          endif
9020      continue
        enddo
        buf=string0(1:lstr)
        call instxt(outfil,
     +        'HELP D''UN MOT_CLE INEXISTANT: "'//buf(1:lstr)//'"')     #FR
c    +        'HELP OF A UNEXISTANT KEY WORD: "'//buf(1:lstr)//'"')     #GB
        call afftxt(outfil)
        call dring
        return
9030    continue
        buf=string0(1:lstr)
        call instxt(outfil,
     +    ' <<<<<<<<<<<<<<<<<<<<<<<<  HELP '//buf(1:lstr)
     +         //' >>>>>>>>>>>>>>>>>>>>>>>>>' )
      endif
      find1=.false.
      do hlp=1,2
        call trunit(nfic2)     ! xxxx.help 
        call ouvrir(nfic2,prefix(1:lprefix)//namhlp(hlp)
     +            ,'FORMATTED,OLD',0,status)
        if(status.ne.0)then
          call instxt(outfil,
     +        'HELP:ERREUR a l''ouverture du fichier "'                 #FR
c    +        'HELP:ERROR while opening the file "'                     #GB
     +            //prefix(1:lprefix)//namhlp(hlp)//'"')
          call afftxt(outfil)
          call dring
          return
        endif
        find=.false.
1       continue
        read(nfic2,'(i4,a)',end=999,err=998)i,buf
        if(i.eq.icod.or.(all.and.i.gt.0))then ! on a trouve le bouton ou impression totale
          if(find)then
            do k=len(buf),1,-1
              if(buf(k:k).ne.' ')goto 444
            enddo
444         continue
            if(k.le.0)then
              buf(1:1)=' '
              k=1
            endif
            call instxt(outfil,buf(1:k))
          else
            find=.true.
            k=longg(buf)
            buf1=' '
            write(buf1,'(a,i4)')'            '//buf(1:k)//' =',i
            do kk=len(buf1),1,-1
              if(buf1(kk:kk).ne.' ')goto 555
            enddo
555         continue
            if(kk.le.0)then
              buf1(1:1)=' '
              kk=1
            endif
            if(all)then
              call instxt(outfil,
     +          ' <<<<<<<<<<<<<<<<<<<<<<<<  HELP '//buf(1:k)
     +          //' >>>>>>>>>>>>>>>>>>>>>>>>>' )
            endif
            call instxt(outfil,buf1(1:kk))
          endif
          find1=.true.
        else
          if(find)then
            find=.false.    ! car possibilite de retrouver le code plus loin
          endif
        endif
        goto 1

998   continue 
c       err
        call instxt(outfil,
     +  'HELP: erreur de lecture dans le fichier "'                     #FR
c    +  'HELP: error while reading the file "'                          #GB
     +          //prefix(1:lprefix)//namhlp(hlp)//'"')
        call dring
        print*,'i=',i,' buf="',buf,'"'
        call afftxt(outfil)
999     continue
c       end of file
        close (nfic2)
      enddo

      if(.not.find1)then 
        call instxt(outfil,'HELP n''a pas trouve????')                  #FR
c       call instxt(outfil,'HELP can not find????')                     #GB
        call dring
      endif
      call afftxt(outfil)
      end

