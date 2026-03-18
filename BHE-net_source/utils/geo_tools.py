import numpy as np
from osgeo import gdal, gdalconst

#  读取tif数据集
def readTif(fileName):
    dataset = gdal.Open(fileName)
    if dataset == None:
        pass
    return dataset

def read_geotiff(filename):
    ds = gdal.Open(filename)
    band = ds.GetRasterBand(1)
    arr = band.ReadAsArray()
    return arr, ds

#  保存tif文件函数
def writeTiff(im_data, im_geotrans, im_proj, path):
    #指定数据类型
    if 'int8' in im_data.dtype.name: #输入的im_data是一个numpy。array类型，dtype的名字来对应gdal的datatype类型
        datatype = gdal.GDT_Byte
    elif 'int16' in im_data.dtype.name:
        datatype = gdal.GDT_UInt16
    else:
        datatype = gdal.GDT_Float32
    if len(im_data.shape) == 3: #形状 gadal读取出来的数据默认按波段、高、宽的形状排列[[每个波段对应的图像位置和值][][]]
        im_bands, im_height, im_width = im_data.shape
    elif len(im_data.shape) == 2: #如果只有二维意味着灰度，即[]，此时在外面再加一维表示波段即[[]]，类型为array，才可以识别为图片数组
        im_data = np.array([im_data]) #再加一维是可以直接实现的
        im_bands, im_height, im_width = im_data.shape

    # 是否处理图像中的NAN值
    deal_NAN = True
    if deal_NAN:
        im_data = np.nan_to_num(im_data)

    # 创建文件
    driver = gdal.GetDriverByName("GTiff") #创建一个带有名字指代驱动器对象
    dataset = driver.Create(path, int(im_width), int(im_height), int(im_bands), datatype) #给出文件的路径，宽度，高度，波段数（倒过来）和数据类型，创建空文件，并确定开辟多大内存，像素值的类型用gdal类型
    #设置头文件信息：仿射变化参数，投影信息，数据体
    if (dataset != None):
        dataset.SetGeoTransform(im_geotrans)  # driver对象创建的dataset对象具有SetGeoTransform方法，写入仿射变换参数GEOTRANS
        dataset.SetProjection(im_proj)  # SetProjection写入投影im_proj
    for i in range(im_bands): #对每个波段进行处理 写入数据体
        dataset.GetRasterBand(i + 1).WriteArray(im_data[i]) #i从0开始，因此GetRasterBand(i+1),每个波段里用writearray写入图像信息数组im_data
    del dataset #写完之后释放内存空间

def write_geotiff(filename, arr, in_ds, zero_convert_NAN=False, recolor=False):

    driver = gdal.GetDriverByName("GTiff")
    # 判断传入的是单波段数据或多波段数据
    if isinstance(arr, list):
        band_nums = len(arr)
    else:
        if arr.shape[0] < 10:
            band_nums = arr.shape[0]
        else:
            band_nums = 1

    if band_nums == 1:
        if arr.dtype == np.float32:
            arr_type = gdal.GDT_Float32
        else:
            arr_type = gdal.GDT_Int32

        out_ds = driver.Create(filename, arr.shape[1], arr.shape[0], 1, arr_type)
        out_ds.SetProjection(in_ds.GetProjection())
        out_ds.SetGeoTransform(in_ds.GetGeoTransform())

        band = out_ds.GetRasterBand(1)
        # 是否处理图像中的NAN值
        if zero_convert_NAN:
            band.SetNoDataValue(0)
        # 重新渲染单波段图像
        if recolor:
            # create color table
            colors = gdal.ColorTable()

            # # set color for each value
            # colors.SetColorEntry(0, (69, 117, 181))
            # colors.SetColorEntry(100, (214, 47, 39))

            # set color table and color interpretation
            band.SetRasterColorTable(colors)
            band.SetRasterColorInterpretation(gdal.GCI_PaletteIndex)

        band.WriteArray(arr)
        band.FlushCache()
        band.ComputeStatistics(False)

        del out_ds
        del band

    else:
        if arr[0].dtype == np.float32:
            arr_type = gdal.GDT_Float32
        else:
            arr_type = gdal.GDT_Int32

        # 三波段数据
        out_ds = driver.Create(
            filename, arr[0].shape[1], arr[0].shape[0], band_nums, arr_type
        )
        out_ds.SetProjection(in_ds.GetProjection())
        out_ds.SetGeoTransform(in_ds.GetGeoTransform())

        # 4. 写入数据
        for i in range(band_nums):
            single_band_data = arr[i]

            band = out_ds.GetRasterBand(i + 1)

            # 是否处理图像中的NAN值
            if zero_convert_NAN:
                band.SetNoDataValue(0)

            band.WriteArray(single_band_data)
            band.FlushCache()

        del out_ds
        del band

# RGB渲染图像颜色（单波段数据）
def get_gradient_color_rgb(from_color_rgb=(69, 117, 181), to_color_rbg=(214, 47, 39), step=80):
    """
    获取渐变色rgb
    :param from_color_rgb: 起始颜色rgb
    :param to_color_rbg: 目标颜色rgb
    :param step: 步数
    :return: 渐变色rgb
    """

    colors_rgb = [((from_color_rgb[0] + (to_color_rbg[0] - from_color_rgb[0]) / step * i),
                   (from_color_rgb[1] + (to_color_rbg[1] - from_color_rgb[1]) / step * i),
                   (from_color_rgb[2] + (to_color_rbg[2] - from_color_rgb[2]) / step * i)) for i in range(step)]
    return colors_rgb


# 创建缩略图, tif_path为原始影像的路径，thumb_path为缩略图路径
def create_thumb(tif_path, thumb_path):
    dataset_img = gdal.Open(tif_path)

    width = dataset_img.RasterXSize #宽度是x方向上的size
    height = dataset_img.RasterYSize #高度是y方向上的size

    gdal.Translate(thumb_path, tif_path, format='JPEG', width=width, height=0, scaleParams=[[]])

# 利用栅格裁剪栅格
def clip_rasterbyimg(raster_dataset, mask_dataset, output_file):

    geoTransform = mask_dataset.GetGeoTransform()
    minx = geoTransform[0]
    maxy = geoTransform[3]
    maxx = minx + geoTransform[1] * mask_dataset.RasterXSize
    miny = maxy + geoTransform[5] * mask_dataset.RasterYSize
    # print([minx, miny, maxx, maxy])

    ds = gdal.Translate(output_file, raster_dataset, projWin=[minx, maxy, maxx, miny])

    ds = None

# 栅格重采样
def reproject_raster(inputfilePath, referencefilefilePath, outputfilePath):
    # 若采用gdal.Warp()方法进行重采样
    # 获取输出影像信息
    inputrasfile = gdal.Open(inputfilePath, gdal.GA_ReadOnly)
    inputProj = inputrasfile.GetProjection()
    # 获取参考影像信息
    referencefile = gdal.Open(referencefilefilePath, gdal.GA_ReadOnly)
    referencefileProj = referencefile.GetProjection()
    referencefileTrans = referencefile.GetGeoTransform()
    bandreferencefile = referencefile.GetRasterBand(1)
    x = referencefile.RasterXSize
    y = referencefile.RasterYSize
    nbands = referencefile.RasterCount
    # 创建重采样输出文件（设置投影及六参数）
    driver = gdal.GetDriverByName('GTiff')
    output = driver.Create(outputfilePath, x, y, nbands, bandreferencefile.DataType)
    output.SetGeoTransform(referencefileTrans)
    output.SetProjection(referencefileProj)
    options = gdal.WarpOptions(srcSRS=inputProj, dstSRS=referencefileProj, resampleAlg=gdalconst.GRA_Bilinear)
    gdal.Warp(output, inputfilePath, options=options)


def get_dataset_band(bandfile):
    """获取dataset并获取dataset的一个band"""
    input_dataset = gdal.Open(bandfile)
    input_band = input_dataset.GetRasterBand(1)

    return [input_dataset, input_band]

# b2 b3 b4 为单波段图像的路径
def merge_band_by_path(b2, b3, b4, output_path):

    bandfile = [b2, b3, b4]

    # 2. 读取dataset并获取band值
    inputdata = []
    for i in range(3):
        inputdata.append(get_dataset_band(bandfile[i]))

    inputdataset_1, inputband_1 = inputdata[0]

    # 3. 创建dataset（要输出的dataset）
    file_driver = gdal.GetDriverByName('Gtiff')
    output_dataset = file_driver.Create(
        output_path, inputband_1.XSize, inputband_1.YSize, 3, inputband_1.DataType
    )
    output_dataset.SetProjection(inputdataset_1.GetProjection())
    output_dataset.SetGeoTransform(inputdataset_1.GetGeoTransform())

    # 4. 写入数据
    for i in range(3):
        inputband_data = inputdata[i][1].ReadAsArray()
        output_dataset.GetRasterBand(i + 1).WriteArray(inputband_data)

    output_dataset.BuildOverviews('average', [2, 4, 8, 16, 32])

    # output_dataset.FlushCache()  # 最终将数据写入硬盘
    # output_dataset = None  # 注意必须关闭tif文件


def merge_band_by_file(b2, b3, b4, output_path):

    inputdata = [b2, b3, b4]

    inputdataset_1, inputband_1 = inputdata[0]

    # 3. 创建dataset（要输出的dataset）
    file_driver = gdal.GetDriverByName('Gtiff')
    output_dataset = file_driver.Create(
        output_path, inputband_1.XSize, inputband_1.YSize, 3, inputband_1.DataType
    )
    output_dataset.SetProjection(inputdataset_1.GetProjection())
    output_dataset.SetGeoTransform(inputdataset_1.GetGeoTransform())

    # 4. 写入数据
    for i in range(3):
        inputband_data = inputdata[i][1].ReadAsArray()
        output_dataset.GetRasterBand(i + 1).WriteArray(inputband_data)

    output_dataset.BuildOverviews('average', [2, 4, 8, 16, 32])

    # output_dataset.FlushCache()  # 最终将数据写入硬盘
    # output_dataset = None  # 注意必须关闭tif文件