#import numpy as np
import torch

def LOSS_OR(pre, label):
    # pre_numpy = pre.cpu().detach().numpy()
    # label_numpy = label.cpu().detach().numpy()
    # a = np.maximum(pre_numpy / label_numpy, label_numpy / pre_numpy)
    #
    # a[label_numpy == 0] = 0
    # a[np.logical_and(a < 1.25, a > 0)] = 1
    # a[a >= 1.25] = 0
    # count_t = np.sum(a)
    # label_numpy[label_numpy > 0] = 1
    # result = count_t / np.sum(label_numpy)

    # Assuming pre and label are already on GPU tensors
    a = torch.maximum(pre / label, label / pre)
    a[label == 0] = 0

    # Combine threshold comparison and assignment
    a[(a < 1.25) & (a > 0)] = 1
    a[a >= 1.25] = 0

    # Calculate count_t using torch.sum directly on the condition
    count_t = torch.sum(a)

    label[label > 0] =1

    # Instead of modifying label, directly use a condition with torch.sum
    result = count_t / torch.sum(label)


    return result

def LOSS_OR_2(pre, label):
    # pre_numpy=pre.cpu().detach().numpy()
    # label_numpy=label.cpu().detach().numpy()
    # a=np.maximum(pre_numpy/label_numpy,label_numpy/pre_numpy)
    # a[label_numpy==0]=0
    # a[np.logical_and(a<1.25*1.25,a>0)]=1
    # a[a>=1.25*1.25]=0
    # count_t=np.sum(a)
    # label_numpy[label_numpy>0]=1
    # result=count_t/np.sum(label_numpy)

    threshold = 1.25 ** 2  # Calculate the threshold value outside of the loop

    a = torch.maximum(pre / label, label / pre)
    a[label == 0] = 0

    # Combine threshold comparison and assignment
    a[(a < threshold) & (a > 0)] = 1
    a[a >= threshold] = 0

    # Calculate count_t using torch.sum directly on the condition
    count_t = torch.sum(a)
    label[label > 0] =1

    # Instead of modifying label, directly use a condition with torch.sum
    result = count_t / torch.sum(label)



    return result

def LOSS_OR_3(pre, label):
    # pre_numpy=pre.cpu().detach().numpy()
    # label_numpy=label.cpu().detach().numpy()
    # a=np.maximum(pre_numpy/label_numpy,label_numpy/pre_numpy)
    # a[label_numpy==0]=0
    # a[np.logical_and(a<1.25*1.25*1.25,a>0)]=1
    # a[a>=1.25*1.25*1.25]=0
    #
    # count_t=np.sum(a)
    # label_numpy[label_numpy>0]=1
    # result=count_t/np.sum(label_numpy)

    threshold = 1.25 ** 3  # Calculate the threshold value outside of the loop

    a = torch.maximum(pre / label, label / pre)
    a[label == 0] = 0

    # Combine threshold comparison and assignment
    a[(a < threshold) & (a > 0)] = 1
    a[a >= threshold] = 0

    # Calculate count_t using torch.sum directly on the condition
    count_t = torch.sum(a)
    label[label > 0] =1

    # Instead of modifying label, directly use a condition with torch.sum
    result = count_t / torch.sum(label)



    return result

def REL(pre, label):
    # pre_numpy = pre.cpu().detach().numpy()
    # label_numpy = label.cpu().detach().numpy()
    # deta = np.abs(pre_numpy-label_numpy)/label_numpy
    #
    # deta[label_numpy==0]=0
    # deta_sum=np.sum(deta)
    # label_numpy[label_numpy>0]=1
    # result=deta_sum/np.sum(label_numpy)

    deta = torch.abs(pre - label) / label

    deta[label == 0] = 0
    deta_sum = torch.sum(deta)
    label[label > 0] = 1
    result = deta_sum / torch.sum(label)

    return result


def getDevice():

    # enable gpu accelaration

    # if torch.cuda.is_available():
    #     # use the last GPU by default
    #     deviceId = opt.deviceId if opt.deviceId != None else torch.cuda.device_count()-1
    #     device = f"cuda:{deviceId}"
    # else:
    #     device = torch.device("cpu")


    if torch.cuda.is_available():  # CUDA
        device_type = "cuda:0"
    elif torch.backends.mps.is_available():  # Apple Metal
        device_type = "mps"

    else:
        device_type = "cpu"

    device = torch.device(device_type)

    print(f"device: {device}")
    return device