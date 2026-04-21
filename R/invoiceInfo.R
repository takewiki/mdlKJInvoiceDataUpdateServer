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
#' invoiceInfoServer()
invoiceInfoUploadServer <- function(input, output, session, dms_token, erp_token) {

  shiny::observeEvent(input$btn_invoiceInfo_click, {
    multi_files_invoiceInfo <- tsui::var_files('multi_files_invoiceInfo')
    fileNames <- multi_files_invoiceInfo()

    if (length(fileNames) == 0 || is.null(fileNames) || (length(fileNames) == 1 && fileNames == "")) {
      tsui::pop_notice("请先上传文件")

    }else
    {

      for (f in fileNames) {

        data <- readxl::read_excel(f,col_types = c("text", "text", "text",
                                                   "text", "text", "text", "text", "text",
                                                   "text", "text", "text"))

        data = as.data.frame(data)

        tsda::db_writeTable2(token = erp_token,table_name = 'rds_t_kj_invoiceInfo_input',r_object = data,append = TRUE)


        mdlKJInvoiceDataUpdatePkg::invoiceInfo_upload(erp_token = erp_token)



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
#' invoiceInfoViewServer()
invoiceInfoViewServer <- function(input, output, session, dms_token, erp_token) {

  shiny::observeEvent(input$btn_invoiceInfo_view, {


    data = mdlKJInvoiceDataUpdatePkg::invoiceInfo_select(erp_token = erp_token)

    tsui::run_dataTable2(id = 'invoiceInfo_resultView',data = data)

    tsui::run_download_xlsx(id = 'dl_invoiceInfo',data = data,filename = '开票信息更新日志.xlsx')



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
#' invoiceInfoServer()
invoiceInfoServer <- function(input, output, session, dms_token, erp_token) {
  invoiceInfoUploadServer(input = input, output = output, session = session, dms_token = dms_token, erp_token = erp_token)



  invoiceInfoViewServer(input = input, output = output, session = session, dms_token = dms_token, erp_token = erp_token)
}
