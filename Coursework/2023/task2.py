import sys
import re
import numpy as np
from numpy import dot
from numpy.linalg import norm
from operator import add
from pyspark import SparkContext

def freqArray(listOfIndices, numberofwords):
    returnVal = np.zeros(20000)
    for index in listOfIndices:
        returnVal[index] = returnVal[index] + 1
    returnVal = np.divide(returnVal, numberofwords)
    return returnVal

def build_zero_one_array(listOfIndices):
    returnVal = np.zeros(20000)
    for index in listOfIndices:
        if returnVal[index] == 0:
            returnVal[index] = 1
    return returnVal

sc = SparkContext(appName="LogisticRegressionTask2")
d_corpusTrain = sc.textFile(sys.argv[1], 1)
numberOfDocsTrain = d_corpusTrain.count()

d_keyAndTextTrain = d_corpusTrain.map(lambda x: (x[x.index('id="') + 4: x.index('" url=')],
                                                x[x.index('">') + 2:][:-6]))
regex = re.compile('[^a-zA-Z]')
d_keyAndListOfWordsTrain = d_keyAndTextTrain.map(lambda x: (str(x[0]), regex.sub(' ', x[1]).lower().split()))

allWords = d_keyAndListOfWordsTrain.flatMap(lambda x: x[1]).map(lambda x: (x, 1))
allCounts = allWords.reduceByKey(add)
topWords = allCounts.top(20000, lambda x: x[1])
topWordsK = sc.parallelize(range(20000))
dictionary = topWordsK.map(lambda x: (topWords[x][0], x))
dictionary.cache()

allWordsWithDocIDTrain = d_keyAndListOfWordsTrain.flatMap(lambda x: ((j, x[0]) for j in x[1]))
allDictionaryWordsTrain = dictionary.join(allWordsWithDocIDTrain)
justDocAndPosTrain = allDictionaryWordsTrain.map(lambda x: (x[1][1], x[1][0]))
allDictionaryWordsInEachDocTrain = justDocAndPosTrain.groupByKey()
allDocsAsNumpyArraysTrain = allDictionaryWordsInEachDocTrain.map(lambda x: (x[0], freqArray(x[1], len(x[1]))))
allDocsAsNumpyArraysTrain.cache()
zeroOrOneTrain = allDocsAsNumpyArraysTrain.map(lambda x: (x[0], build_zero_one_array(np.where(x[1] > 0)[0])))
dfArrayTrain = zeroOrOneTrain.reduce(lambda x1, x2: ("", np.add(x1[1], x2[1])))[1]
idfArrayTrain = np.log(np.divide(np.full(20000, numberOfDocsTrain), dfArrayTrain))
allDocsAsNumpyArraysTFidfTrain = allDocsAsNumpyArraysTrain.map(lambda x: (1 if 'AU' in x[0] else 0, np.multiply(x[1], idfArrayTrain)))
allDocsAsNumpyArraysTFidfTrain.cache()
r = np.repeat(0, 20000)
lr = 0.001
precision = 0.1
cost_old = 0
i = 0
lam = 0.005

while (i >= 0):
    xy = allDocsAsNumpyArraysTFidfTrain
    cost = xy.map(lambda x: -x[0] * np.dot(r, x[1]) + np.log(1 + np.exp(np.dot(r, x[1])))).reduce(add) + lam * np.sqrt(sum(r**2))
    r_deriv = (xy.map(lambda x: ((-x[1] * x[0]) + (x[1] * np.exp(np.dot(r, x[1])) / (1 + np.exp(np.dot(r, x[1])))))).reduce(add)) + (2 * lam * r)
    if (i >= 1):
        if (cost < cost_old):
            lr = lr * 1.05
        else:
            lr = lr * 0.5
    if (abs(cost - cost_old) <= precision):
        print('Cost stopped decreasing at: ', i)
        break
    cost_old = cost
    r = r - lr * r_deriv
    i = i + 1

print('Top 5 words most strongly related to an Australian court case:\n',
      dictionary.filter(lambda x: x[1] in (np.argsort(r)[-5:])).collect())

sc.stop()
