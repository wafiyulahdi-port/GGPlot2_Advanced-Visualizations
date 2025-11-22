install.packages('openxlsx')


library(ggplot2)
library(scales)
library(dplyr)
library(openxlsx)
library(ggridges)


write.xlsx(mpg, 'data_mpg.xlsx')
write.xlsx(Salaries, "salary.xlsx")


data(Salaries, package="carData")
data(gapminder, package="gapminder")


data = mpg %>% 
  group_by(class, drv) %>% 
  summarize(n = n()) %>% 
  mutate(pct = n/sum(n), 
         lbl = scales::percent(pct))

gapdata = filter(gapminder,
                 country == "United States")

datasal = Salaries %>%
  group_by(rank) %>%
  summarize(mean_salary = mean(salary))


ggplot(data,
       aes(x = factor(class,
                      levels = c("2seater", "subcompact",
                                 "compact", "midsize",
                                 "minivan", "suv", "pickup")),
           y = pct,
           fill = factor(drv,
                         levels = c("f", "r", "4"),
                         labels = c("front-wheel",
                                    "rear-wheel",
                                    "4-wheel")))) +
  geom_bar(stat = "identity",
           position = "fill") +
  scale_y_continuous(breaks = seq(0, 1, .2),
                     label = percent) +
  geom_text(aes(label = lbl),
            size = 3,
            position = position_stack(vjust = 0.5)) +
  scale_fill_brewer(palette = "Set2") +
  labs(y = "Percent",
       fill = "Drive Train",
       x = "Class",
       title = "Automobile Drive by Class") +
  theme (axis.text.x = element_text(angle = 45,
                                    hjust = 1))


ggplot(Salaries,
       aes(x = yrs.since.phd,
           y = salary)) +
  geom_point(color="cornflowerblue",
             size = 2,
             alpha = .8) +
  geom_smooth(method = "lm",
              formula = y ~ poly(x, 2),
              color = "indianred3") +
  scale_y_continuous(label = scales::dollar,
                     limits = c(50000, 250000)) +
  scale_x_continuous(breaks = seq(0, 60, 10),
                     limits=c(0, 60)) +
  labs(y = "Academic Salary",
       x = "Years of Experience",
       title = "college professor by experience and salary",
       subtitle = "month salary on 2008-2009 period")


ggplot(gapdata,
       aes(x = year,
           y = lifeExp)) +
  geom_line(size = 1,
            alpha = 7,
            color = "grey") +
  geom_point(size = 2.5,
             color = "steelblue") +
  labs(y = "life expect by years",
       x = "years",
       title = "life expect over time",
       subtitle = "case study on US (1952-2007)")
  
                  
ggplot(datasal,
       aes(x = factor(rank,
              labels = c("Assistant\nProfessor",
                         "Associate\nProfessor",
                         "Full\nProfessor")),
           y = mean_salary)) +
  geom_bar(stat = "identity",
           fill = "cornflowerblue") +
  geom_text(aes(label = dollar(mean_salary)),
            vjust = -0.25) +
  scale_y_continuous(breaks = seq(0, 130000, 20000),
                     label = dollar) +
  labs(title = "Mean Salary by Rank",
       subtitle = "9-month academic salary for 2008-2009",
       x = "",
       y = "")


ggplot(Salaries,
       aes(x = rank,
           y = salary)) +
  #geom_density(alpha = 0.5) +
  geom_violin(fill = "cornflowerblue",
              alpha = .7) +
  geom_boxplot(width = .2,
               fill = "orange",
               outlier.color = "orange",
               outlier.size = 2) +
               #alpha = .7
               #notch = TRUE)
  labs(title = "Salary distri by year")

ggplot(mpg, 
       aes(x = cty,
           y = class,
           fill = class)) +
  geom_density_ridges() +
  theme_ridges() +
  labs("highay by auto class") +
  theme(legend.position = "none")

  
