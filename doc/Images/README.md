# Image Gallery - KeyNote NF 3.0

[Return to the main repository](https://github.com/dpradov/keynote-nf#keynote-nf)


### 1. Main View
The starting node of the help file, developed using KeyNote NF’s own file format (.knt). 
It demonstrates how multiple tabs or folders can be created (in the image, "KNT Help" and "What's New"). Visible are the tree panel on the left
(showing the node hierarchy, with filtering controls at the bottom), the editor panel in the center (with an optional information bar at its base), and the resources panel on the right (with the search tab selected).

![Main View](Img1.png)

<br><br>

### 2. Search Panel
An example of the search panel in use, displaying a list of results. For each match, an excerpt of the text is shown, with the search terms highlighted.
In this example, the terms "Shift+Tab" and "tree" are being searched for within the same sentence. If the terms had been separated by "..." instead 
of "..", the search would look for matches within the same paragraph. For this specific search, "All words" was selected as the search type under the Options tab.
As you navigate through the results, the central panel updates to display the corresponding note, with the search term highlighted.

![Search Panel](Img2.png)

<br>

The following screenshot shows the options available in the search panel, which allow for combining searches within the text content with criteria such
as creation or modification date ranges, the inclusion or exclusion of specific tags, and more. Additionally, as shown in the help text, you can use a
specific syntax to perform advanced searches. This includes filtering by the date of last modification (e.g., "-2 token" will search for "token" in notes
modified within the last 2 days), by protection status, by restricting results to terms located within the same paragraph or sentence, or to emphasized words.

![Search criteria](Img11.png)

<br><br>

### 3. Using images
This screenshot shows the application's help section regarding the use of images in KeyNote. It uses an image (the very one displayed in the help text)
to illustrate how any image can be viewed using the internal viewer (or an external one).

![Screenshot 3](Img3.png)

<br>

The following screenshot displays the available options for managing images: the default storage method for new files (embedded within the file
—in RTF or binary format—, or external, in a folder or in a ZIP file), the preferred format to use when pasting, etc.
The image shows several viewers open at the same time—a possibility enabled by deselecting "Single instance." Conversely, if both "Single instance"
and "Hot track" are selected, you can keep a single viewer open that updates to display whichever image is selected (via mouse or keyboard), regardless
of whether that image is currently visible (the editor might, for instance, be displaying only a marker for an image).

![Image usage options](Img6.png)

<br>

The storage method for images in a specific .knt file can be adjusted via **File | Properties**, under the "Settings" tab:

![Configuring image storage](Img10.png)

<br><br>

### 4. Alarms
KeyNote allows you to set alarms in a .KNT file. You can associate multiple alarms with a single node, or even directly with a folder.
You can enable or disable alarm pop-ups, as well as toggle sound alerts for when an alarm goes off.

![Alarms](Img4.png)

<br><br>

### 5. Capturing from the clipboard
This shows various options available when pasting information from the clipboard.
Information that can be pasted includes content copied from web browsers (HTML), as shown in the following screenshot, where the content of a page
about Diego Velázquez has been pasted. When pasting, you can choose to include all available formatting or use "Plain text mode", and specify exactly
what to include, for example, all formatting except paragraph-level styles, or only font styles and links, etc.

![Clipboard capture](Img5.png)


<br><br>

### 6. Node filtering
The following screenshot demonstrates how to filter nodes in the tree by typing parts of words. You can also filter based on tags or the flagged state
of the nodes. Additionally, advanced syntax is available, allowing you to filter for nodes modified within the last X days, encrypted nodes, etc.
This filtering can also be combined with the criteria set in the "Find" tab of the resources panel (when "Filter folder[s] is checked before searching)

![Node filtering](Img7.png)

<br><br>

### 7. Folding and unfolding
It is very easy to fold blocks of text to make the displayed information more compact. This is particularly useful for work notes (for instance,
to group tasks that need to be completed).
The screenshot shows that images, links, and any other type of content can be included within a folded block. It is even possible to nest folded blocks.

![Folding and unfolding](Img8.png)

<br><br>

### 8. Using Tags
The following screenshot shows an excerpt from the help documentation explaining the use of tags within the application. 
You can see that the selected node ("New node") has been tagged with "DOC" and "Example." On the right, in the resources panel, 
the tags available in the file are displayed.
At the bottom of the tree panel, there is a control displaying a grayed-out "#" character. This field allows you to filter the tree based on node tags.
(As shown in [Search criteria](Img11.png), it is possible to perform searches by narrowing down results based on the presence or absence of specific tags)

![Using tags](Img9.png)

<br><br>

### 9. Using Multiple Entries in a Note

The following two screenshots show some of the possibilities offered by working with multiple entries within a single note, a feature available
since version 3.0.
In the first screenshot, three panels are visible in the Query Layout (TL, C, and BL) with the first entry in the central panel currently selected.
The top panel (TL) is linked to the "Summary" tag.
In this example, the central panel (C) is configured to display all entries, with no filters applied. In this case, the entry shown in the TL panel
(which carries the "Summary" tag) also appears here, with its header dimmed. The bottom panel has been set as the preferred panel for editing.
Any panel can toggle between a multi-entry mode (like the central panel in the screenshot) and a single-entry mode.

![Using entries: Example in Query Layout](Img12.png)

<br>

The second screenshot shows another node (with similar entries) being worked on within the Editing Layout.
This image demonstrates that up to five panels can be open simultaneously. In this example, the central panel (C) is in multi-entry mode, 
filtered to show only those entries that contain the word "excerpt." The "Show Excerpts" option has also been selected, in order to display only those fragments (complete paragraphs) that contain the search terms.

![Use of entries. Example in Editing Layout / Filtering of entries](Img13.png)

<br><br>

[Back to top](#image-gallery---keynote-nf-30)
