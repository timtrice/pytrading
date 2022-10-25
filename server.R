shinyServer(function(input, output, session) {
  
  test()
  
  output$rs_matrix <- renderPlot({ build_rs_matrix(input)})
  
  output$rv_matrix <- renderPlot({ build_rv_matrix(input)})
  
})