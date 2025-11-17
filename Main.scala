import scala.concurrent._
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._

 //Вычисление определенного интеграла методом Монте-Карло с параллелизацией
 //f функция, интеграл которой вычисляется
 //l левая граница интегрирования
 //r правая граница интегрирования
 //pointsNumber общее количество случайных точек
 //threadsNumber количество потоков для параллелизации
 //return приближенное значение интеграла

object MonteCarloIntegration {
  def integralMonteCarlo(f: Double => Double, l: Double, r: Double, pointsNumber: Int, threadsNumber: Int): Double = {

    //ЭТАП 1: ПОДГОТОВКА И ВЫЧИСЛЕНИЕ ОГРАНИЧИВАЮЩЕГО ПРЯМОУГОЛЬНИКА

    // Шаг1: Вычисление ширины интервала интегрирования
    val width: Double = r - l

    // Шаг2: Точное определение высоты ограничивающего прямоугольника
    // Вместо простого взятия f(l) и f(r) ищем максимум функции на всем отрезке
    val step = (r - l) / 1000.0  // Делим отрезок на 1000 частей для точности
    val maxY = (0 to 1000).map(i => f(l + i * step)).max  // Находим максимальное значение функции
    val minY = 0.0  // Предполагаем, что функция неотрицательная на отрезке [l, r]
    val height: Double = maxY - minY  // Высота прямоугольника

    // Шаг3: Вычисление площади ограничивающего прямоугольника
    val totalArea: Double = width * height

    // Шаг4: Распределение точек по потокам
    val pointsPerThread: Int = pointsNumber / threadsNumber

    //ЭТАП 2: ПАРАЛЛЕЛЬНОЕ ВЫПОЛНЕНИЕ (РАЗДЕЛЕНИЕ РАБОТЫ)

    // Шаг1: Создание Future для каждого потока
    // Каждый Future возвращает количество точек под графиком в своем потоке
    val futures = (0 until threadsNumber).map { i =>
      Future {
        // Локальный счетчик точек под графиком для текущего потока
        var pointsInside: Int = 0

        // Шаг2: Генерация случайных точек в текущем потоке
        for (j <- 0 until pointsPerThread) {
          // Генерация случайной координаты x в интервале [l, r]
          val randomX: Double = l + (r - l) * scala.util.Random.nextDouble()

          // Генерация случайной координаты y в интервале [minY, maxY]
          val randomY: Double = minY + height * scala.util.Random.nextDouble()

          // Шаг 2.3: Проверка условия попадания точки под график
          if (randomY <= math.abs(f(randomX))) {
            pointsInside += 1  // Увеличиваем локальный счетчик
          }
        }

        // Возвращаем количество точек под графиком из этого потока
        pointsInside
      }
    }

    // ЭТАП 3: АГРЕГАЦИЯ РЕЗУЛЬТАТОВ (ОБЪЕДИНЕНИЕ)

    // Шаг1: Ожидание завершения каждого Future и получение результатов
    // Преобразуем Future[Int] в Int с помощью Await.result для каждого элемента
    val partialResults = futures.map(fut => Await.result(fut, Duration.Inf))

    // Шаг2: Суммирование всех частичных результатов
    // Reduce объединяет все элементы списка с помощью операции сложения
    val totalPointsInside = partialResults.reduce((a, b) => a + b)

    // Шаг3: Вычисление итогового интеграла по формуле Монте-Карло
    // Integral ≈ (Количество точек под графиком / Общее количество точек) × Площадь прямоугольника
    val totalPointsThrown = pointsPerThread * threadsNumber.toDouble
    val integral: Double = (totalPointsInside.toDouble / totalPointsThrown) * totalArea

    // Возвращаем окончательный результат
    integral
  }

  //ПРИМЕР ИСПОЛЬЗОВАНИЯ И ТЕСТИРОВАНИЯ

   //Тестовая линейная функция: f(x) = x
   //Точное значение интеграла на [0, 10]: ∫x dx = (1/2)x² = 50.0

  val linearFunction: Double => Double = (x: Double) => x

  def main(args: Array[String]): Unit = {
    // Параметры вычисления
    val lowerBound: Double = 0.0
    val upperBound: Double = 10.0
    val totalPoints: Int = 1000000
    val numThreads: Int = 4

    // Вызов функции вычисления интеграла
    val result: Double = integralMonteCarlo(linearFunction, lowerBound, upperBound, totalPoints, numThreads)

    // Вывод результатов
    println("MONTE CARLO INTEGRATION COMPUTATION")
    println(s"Function: f(x) = x")
    println(s"Integration interval: [$lowerBound, $upperBound]")
    println(s"Number of threads: $numThreads")
    println(s"Total number of points: $totalPoints")
    println(s"Exact integral value: 50.0")
    println(s"Approximate value: $result")
    println(s"Error: ${math.abs(result - 50.0)}")
    println(s"Relative error: ${math.abs(result - 50.0) / 50.0 * 100}%")
  }
}