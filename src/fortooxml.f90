module fortooxml
    !! Office Open XML in one module: lossless XML, packages and Word documents
    !! read into the common model (fortdoc), with their edits, and Word
    !! documents written from the model.
    use ooxml_xml
    use ooxml_package
    use ooxml_props
    use ooxml_docx
    use ooxml_math
    use ooxml_omml
    use ooxml_pptx
    use ooxml_xlsx
    use ooxml_chart
    use ooxml_edit
    use ooxml_write
    implicit none
    public
end module fortooxml
