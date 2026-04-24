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
#' manualInvoiceServer()
manualInvoiceUploadServer <- function(input, output, session, dms_token, erp_token) {

  shiny::observeEvent(input$btn_manualInvoice_click, {
    multi_files_manualInvoice <- tsui::var_files('multi_files_manualInvoice')
    fileNames <- multi_files_manualInvoice()

    if (length(fileNames) == 0 || is.null(fileNames) || (length(fileNames) == 1 && fileNames == "")) {
      tsui::pop_notice("请先上传文件")

    }else
    {

      for (f in fileNames) {

        data <- readxl::read_excel(f,col_types = c("text", "text", "numeric", "text", "text", "date"))


        data = as.data.frame(data)

        tsda::db_writeTable2(token = erp_token,table_name = 'rds_t_kj_manualInvoice_input',r_object = data,append = TRUE)


        mdlKJInvoiceDataUpdatePkg::manualInvoice_upload(erp_token = erp_token)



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
#' manualInvoiceViewServer()
manualInvoiceViewServer <- function(input, output, session, dms_token, erp_token) {

  shiny::observeEvent(input$btn_manualInvoice_view, {


    data = mdlKJInvoiceDataUpdatePkg::manualInvoice_select(erp_token = erp_token)

    tsui::run_dataTable2(id = 'manualInvoice_resultView',data = data)

    tsui::run_download_xlsx(id = 'dl_manualInvoice',data = data,filename = '开票名称规格对照表更新日志.xlsx')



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
#' manualInvoiceServer()
manualInvoiceServer <- function(input, output, session, dms_token, erp_token) {
  manualInvoiceUploadServer(input = input, output = output, session = session, dms_token = dms_token, erp_token = erp_token)



  manualInvoiceViewServer(input = input, output = output, session = session, dms_token = dms_token, erp_token = erp_token)
}
