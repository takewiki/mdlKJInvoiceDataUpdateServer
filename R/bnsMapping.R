#' 处理逻辑
#'
#' @param input 输入
#' @param output 输出
#' @param session 会话
#' @param dms_token 口令
#' @param erp_token 口令
#'
#' @return 返回值
#' @export
#'
#' @examples
#' bnsMappingServer()
bnsMappingUploadServer <- function(input, output, session, dms_token, erp_token) {

  shiny::observeEvent(input$btn_bnsMapping_click, {
    multi_files_bnsMapping <- tsui::var_files('multi_files_bnsMapping')
    fileNames <- multi_files_bnsMapping()

    if (length(fileNames) == 0 || is.null(fileNames) || (length(fileNames) == 1 && fileNames == "")) {
      tsui::pop_notice("请先上传文件")

    }else
    {

      for (f in fileNames) {

        data <- readxl::read_excel(f,col_types = c("text", "text", "text", "text", "text", "text", "text", "text", "text"))

        data = as.data.frame(data)

        tsda::db_writeTable2(token = erp_token,table_name = 'rds_t_kj_bnsMapping_input',r_object = data,append = TRUE)


        mdlKJInvoiceDataUpdatePkg::bnsMapping_upload(erp_token = erp_token)



      }



    }

    tsui::pop_notice("上传成功")

    print("===== 处理完成 =====")
  })
}



#' 处理逻辑
#'
#' @param input 输入
#' @param output 输出
#' @param session 会话
#' @param erp_token 口令
#'
#' @return 返回值
#' @export
#'
#' @examples
#' bnsMappingViewServer()
bnsMappingViewServer <- function(input, output, session, dms_token, erp_token) {

  shiny::observeEvent(input$btn_bnsMapping_view, {


    data = mdlKJInvoiceDataUpdatePkg::bnsMapping_select(erp_token = erp_token)

    tsui::run_dataTable2(id = 'bnsMapping_resultView',data = data)

    tsui::run_download_xlsx(id = 'dl_bnsMapping',data = data,filename = '开票名称规格对照表更新日志.xlsx')



  })



}



#' 处理逻辑
#'
#' @param input 输入
#' @param output 输出
#' @param session 会话
#' @param erp_token 口令
#'
#' @return 返回值
#' @export
#'
#' @examples
#' bnsMappingServer()
bnsMappingServer <- function(input, output, session, dms_token, erp_token) {
  bnsMappingUploadServer(input = input, output = output, session = session, dms_token = dms_token, erp_token = erp_token)



  bnsMappingViewServer(input = input, output = output, session = session, dms_token = dms_token, erp_token = erp_token)
}
