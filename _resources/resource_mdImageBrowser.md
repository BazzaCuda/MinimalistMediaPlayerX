Wiki Page: [Image & Thumbnail Browser Overview](https://minimalistmediaplayer.com/image/overview)<br />

Help Page: [Adjust Image](Adjust_Image)<br />
Help Page: [File Control](File_Control)<br />
Help Page: [Screenshots](Screenshots)<br />
<br />
Config Dialog: [Slideshows](ConfigDialog:Slideshows)<br />
Config Dialog: [Repeat Delay](ConfigDialog:Repeat_Delay)<br />
Config Dialog: [Start in Browser](ConfigDialog:General)<br />
Config Dialog: [Playlist Filter](ConfigDialog:Playlist_Filter)<br />
<br />

------
**Best/Recommended Practice for operating MMP**

- best practice is to set [_Open Image in Browser_ and _Exit Browser = Exit MMP_](ConfigDialog:General)
- also set your [Playlist Filter](ConfigDialog:Playlist_Filter) to **_Audio & Video_**
- this will operate **MMP** as, in effect, two applications in one:
    - the **Main Media Window** will handle audio and video files
    - the **Image & Thumbnail Browser** will handle images
<br />
<br />

- after running the _mmp-install.bat_ file that ships with **MMP**, opening an _audio_ or _video_ file from your File Explorer software will launch **MMP** into the **Main Media Window**
- conversely, opening an _image_ file from your File Explorer software will launch **MMP** directly into the **Image & Thumbnail Browser**
- hitting **[Escape]** to exit either of the windows will close **MMP**

------
<div align="center">
<b>Image & Thumbnail Browser</b><br />
</div>

With the **Image & Thumbnail Browser** you can browse through your entire image library as thumbnails and/or full size
- the four arrow keys are very powerful, whether in Image Mode or Thumbnail Mode
- you can browse through an entire drive with just the arrow keys, automatically skipping folders which don't contain images
- the status bar at the bottom of the window will display the **X:Y** dimensions of the image file
- it will also display the **"D: X:Y"** dimensions that it's currently being **D**isplayed at
- this information is important when saving [Screenshots](Screenshots)
<br />
<br />

You can drop back to the **Main Media Window** at any time
<br />
<br />

| Control | Action |
| ------- | ------ |
| **[Esc]ape** | exit **MMP** |
| Ctrl-**[X]** | e[X]it the Image & Thumbnail Browser and drop back into the Main Media Window  |
| click "**x**"    | click the standard Windows "x" in the top righthand corner - _same as above_ |
| click Audio/Video panel | click the Audio/Video alert panel in the status bar, even when it's not lit up - _same as above_ |

<br />

You can return to the **Image & Thumbnail Browser** or launch it at any time<br /> from the **Main Media Window**
<br />

| Control | Action |
| ------- | ------ |
| Main Media Window ||
| Ctrl-**[I]**                | on an image, open this [I]mage in the [I]mage & Thumbnail Browser |
| **[T]**                     | on an image, open the Image & [T]humbnail Browser in Thumbnail Mode |
| **[T]**                     | on an audio or video file, [Tab](Tabbing) as normal |
| **[Y]**                     | on any media file, open the Image & Thumbnail Browser in Thumbnail Mode |
| &nbsp; ||
| Additional ||
| Ctrl-**[F]**                | open your [F]ile Explorer at the current [F]older |

**Window Control**

| Control | Action |
| ------ | ------ |
| **[G]** | [G]reater window size |
| Ctrl-**[G]** | un[G]reater window size |
| **[H]** | Center window [H]orizontally and Vertically and re-activate [Auto-Center](Auto-Center)|
| left click and hold | drag window around the desktop |

**Browsing Folders of Images**

| Control | Action |
| ------ | ------ |
|**[&rarr;]**&nbsp;right&nbsp;arrow| show NEXT image or thumbnail page |
|**[&larr;]**&nbsp;left&nbsp;arrow | show PREVIOUS image or thumbnail page |
| &nbsp; ||
|**[TAB]** | show NEXT image or thumbnail page |
|Ctrl-**[TAB] | show PREVIOUS image or thumbnail page |
| &nbsp; ||
|**[W]** | [W]atch, ie.show, NEXT image or thumbnail page |
|**[Q]** | show PREVIOUS image or thumbnail page (Q is previous to W on a QWERTY keyboard) |
| &nbsp; ||
|**[ENTER]** | show NEXT image or thumbnail page |
| &nbsp; ||
|**[A]** | show FIRST image or thumbnail page |
|**[HOME]** | show FIRST image or thumbnail page |
| &nbsp; ||
|**[Z]** | show LAST image or thumbnail page |
|**[END]** | show LAST image or thumbnail page |

**Folder Navigation**

| Control | Action |
| ------ | ------ |
| **[&darr;]**&nbsp;down&nbsp;arrow| go DOWN one folder |
| **[&uarr;]**&nbsp;up&nbsp;arrow | go UP one folder |
| &nbsp; ||
| **[D]** | go DOWN one folder/[D]irectory |
| **[E]** | go UP one folder/Directory (E is up from D on a QWERTY keyboard) |
| Ctrl-**[D]** | go UP one folder/[D]irectory |

_**Folders which don't contain any images will be skipped until MMP finds a folder which does!**_
<br />

**Thumbnails**

| Control | Action |
| ------ | ------ |
| **[T]** | show a page of thumbnails starting with the current image or return from the thumbnails back to the current image |
|**Shift [&uarr;]**&nbsp;up&nbsp;arrow| increase the size of the thumbnails |
|**Shift&nbsp;[&darr;]**&nbsp;down&nbsp;arrow| decrease the size of the thumbnails |
| **[M]** | resize the window to show the maximum of **rows** which fit your screen |
| left click | click on a thumbnail to view the full image |

**Resizing the Thumbnails Page**

When showing a page of thumbnails, you can resize the window to show more thumbnails per row<br />
- you can resize either by grabbing the window border and dragging or by using **[G]** and Ctrl-**[G]**
- this will cause **MMP** to immediately refresh the thumbnails to draw as many per row as possible, and as many columns as possible
- because of this redrawing, it is preferable to not resize by dragging the window border
- **[G]** will recalculate the window size required to accommodate another column and another row of thumbnails
- Ctrl-**[G]** will recalculate the window size required to reduce the display by one column and one row of thumbnails
- resizing the window and redrawing the thumbnails is quicker this way
- once you have reached the maximum number of rows (with **[M]** or **[G]**), subsequently pressing **[G]** will expand the number of columns width-ways until the maximum window size is reached

**Adjust Image** (Brightness, Contrast, Gamma, Saturation)<br />
Help Page: [Adjust Image](Adjust_Image)<br />
| Control | Action |
| ------ | ------ |
| **[BACKSPACE]** | reset all image adjustments |

**Auto-Center**<br />
Help Page: [Auto-Center](Auto-Center)<br />

**File Control** (renaming and deleting files)<br />
Help Page: [File Control](File_Control)<br />

**Opening an Image in an External App**<br />
Help Page: [External Apps](External_Apps)<br />

**Panning / Scrolling the Image**<br />
Help Page: [Panning](Panning)<br />

**Rotation**<br />
Help Page: [Rotation](Rotation)<br />

**Screenshots**<br />
Help Page: [Screenshots](Screenshots)<br />

**User-Defined Folders**<br />
Help Page: [User-Defined Folders](User_Folders)<br />

**Zoom**<br />
Help Page: [Zoom](Zoom)<br />

**Slideshows**<br />
Help Page: [Slideshows](Slideshows)<br />

**Slideshow Controls**

| Control | Action |
| ------ | ------ |
|**[Spacebar]** | start or pause a slideshow - will loop to first image |
|Ctrl-**[Spacebar]** | start (or pause) a slideshow in reverse order - will loop to last image |
|**[/]** | increase slideshow speed by 100ms |
|**[\\]** | decrease slideshow speed by 100ms |
| right click | pause/resume slideshow |

